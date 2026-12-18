use anyhow::Context;

#[derive(Debug, serde::Deserialize)]
struct Config {
    document: String,
    targets: Vec<String>,
}

fn generate(cfg_file: Option<String>) -> Result<(), anyhow::Error> {
    // where to source inputs from
    let cfg_file: &str = match cfg_file {
        Some(ref s) => s,
        None => "rdf_gen.yml",
    };
    // read inputs from file
    let f = std::fs::File::open(cfg_file)?;
    let cfg: Config = serde_yaml::from_reader(f)?;
    // parse document and its dependencies
    let (filenames, documents) = redfield_parse::parse_file(cfg.document)?;
    // run each requested code generator
    for target in &cfg.targets {
        let files = generate_for_target(target, &filenames, &documents)
            .with_context(|| format!("code generation failed for target `{}`", target))?;
        for file in files {
            if let Some(parent) = std::path::Path::new(&file.filename).parent() {
                if !parent.as_os_str().is_empty() {
                    std::fs::create_dir_all(parent)
                        .with_context(|| format!("failed to create directory `{}`", parent.display()))?;
                }
            }
            std::fs::write(&file.filename, &file.contents)
                .with_context(|| format!("failed to write `{}`", file.filename))?;
        }
    }
    Ok(())
}

fn generate_for_target(
    target: &str,
    filenames: &[String],
    documents: &[redfield_parse::Document],
) -> Result<Vec<redfield_codegen::OutputFile>, anyhow::Error> {
    match target {
        "rust" => Ok(redfield_codegen_rust::generate(filenames, documents)),
        "go" => Ok(redfield_codegen_go::generate(filenames, documents)),
        "python" => Ok(redfield_codegen_python::generate(filenames, documents)),
        "typescript" => Ok(redfield_codegen_typescript::generate_typescript(
            filenames, documents,
        )),
        "javascript" => Ok(redfield_codegen_typescript::generate_javascript(
            filenames, documents,
        )),
        _ => Err(anyhow::anyhow!("unknown codegen target `{}`", target)),
    }
}

fn main() -> Result<(), anyhow::Error> {
    let mut args = std::env::args().skip(1);
    let subcmd = args.next();
    match subcmd.as_deref() {
        Some("gen") | None => generate(args.next()),
        Some(c) => Err(anyhow::Error::msg(format!("unknown command `{}`", c))),
    }
}
