use anyhow::Context;
use std::process::{Command, Stdio};
mod generate;

#[derive(Debug, serde::Serialize)]
struct CodeGenerationRequest {
    filenames: Vec<String>,
    documents: Vec<redfield_parse::Document>,
}

#[derive(Debug, serde::Deserialize)]
struct Plugin {
    command: String,
    arguments: Vec<String>,
}

#[derive(Debug, serde::Deserialize)]
struct CodeGenerationResponse {
    filenames: Vec<String>,
    contents: Vec<String>,
}

#[derive(Debug, serde::Deserialize)]
struct Config {
    document: String,
    plugins: Vec<Plugin>,
}

#[derive(Debug)]
struct MissingInputFile;

impl std::error::Error for MissingInputFile {}
impl std::fmt::Display for MissingInputFile {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "missing input file argument")
    }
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
    // parse document
    let (filenames, documents) = redfield_parse::parse_file(cfg.document)?;
    // generate codegen request
    let cgr = CodeGenerationRequest {
        filenames,
        documents,
    };
    let codegen_req = serde_json::to_string(&cgr).context("failed to encode codegen request")?;
    let len: u32 = codegen_req.len().try_into().unwrap();
    for plugin in cfg.plugins {
        // call each plugin with request
        let mut cmd = Command::new(&plugin.command);
        cmd.stdin(Stdio::piped()).stdout(Stdio::piped());
        for arg in plugin.arguments {
            cmd.arg(arg);
        }
        let mut child = cmd.spawn().context("failed to spawn child process")?;
        let mut stdin = child.stdin.take().context("missing child process stdin")?;
        let mut stdout = child
            .stdout
            .take()
            .context("missing child process stdout")?;
        std::io::Write::write_all(&mut stdin, &len.to_le_bytes())
            .context("failed to write to child stdin")?;
        std::io::Write::write_all(&mut stdin, codegen_req.as_bytes())
            .context("failed to write to child stdin")?;
        let mut buf = [0u8; 4];
        std::io::Read::read_exact(&mut stdout, &mut buf)
            .context("failed to read from child stdout")?;
        let len = u32::from_le_bytes(buf);
        let reader = std::io::Read::take(stdout, len as u64);
        let CodeGenerationResponse {
            filenames,
            contents,
        } = serde_json::from_reader(reader).context("failed to read or parse plugin response")?;
        child.wait().context("child process failed")?;
        // process the response
        for (fname, content) in std::iter::zip(filenames, contents) {
            let mut f = std::fs::OpenOptions::new()
                .create(true)
                .write(true)
                .open(fname)
                .context("failed to open or create generated file")?;
            std::io::Write::write_all(&mut f, content.as_bytes())
                .context("failed to write to generated file")?;
        }
    }
    Ok(())
}

fn main() -> Result<(), anyhow::Error> {
    let mut args = std::env::args().skip(1);
    let subcmd = args.next();
    match subcmd.as_deref() {
        Some("gen") | None => generate(args.next()),
        Some(c) => Err(anyhow::Error::msg(format!("unknown command `{}`", c))),
    }
}
