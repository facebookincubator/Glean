/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

use std::fs::File;
use std::fs::OpenOptions;
use std::path::Path;
use std::path::PathBuf;

use anyhow::Context;
use anyhow::Error;
use anyhow::Result;
use anyhow::anyhow;
use clap::Parser;
#[cfg(feature = "facebook")]
use fbinit::FacebookInit;
use protobuf::Message;
use serde::Deserialize;
use serde::Serialize;
use tracing::info;
use tracing::warn;

#[cfg(not(feature = "facebook"))]
mod proto {
    include!(concat!(env!("OUT_DIR"), "/proto_gen/mod.rs"));
}
#[cfg(not(feature = "facebook"))]
use proto::scip::Index;
#[cfg(feature = "facebook")]
use proto_rust::scip::Index;

use crate::angle::Env;
use crate::excluded_paths::ExcludedPaths;
use crate::lsif::LanguageId;

mod angle;
mod excluded_paths;
mod lsif;
mod output;

/// CLI for converting SCIP to Glean facts json
#[derive(Parser, Debug)]
#[command(
    author = "rl_code_authoring",
    about = "CLI for converting SCIP to Glean facts json"
)]
struct BuildJsonArgs {
    #[arg(short, long)]
    input: Vec<PathBuf>,
    #[arg(short, long)]
    output: PathBuf,

    #[arg(
        long,
        help = "Infer language for .java and .hk files when language is not set"
    )]
    infer_language: bool,

    #[arg(
        long,
        help = "The default language to use for files without a recognized extension."
    )]
    language: Option<String>,

    #[arg(long, help = "Prefix to prepend to filepaths.")]
    root_prefix: Option<String>,

    #[arg(long, help = "Strip this prefix from the filepaths")]
    strip_prefix: Option<String>,

    #[arg(
        long,
        help = "Root directory for source files. When set, enables src.FileLines emission by reading files from disk at <source-root>/<relative-path>"
    )]
    source_root: Option<PathBuf>,

    #[arg(
        long,
        help = "JSON array of repository-relative source path prefixes to exclude before decoding documents"
    )]
    exclude_path_prefixes: Option<PathBuf>,

    #[arg(
        long,
        help = "Shards the JSON graph into subgraphs. Subgraphs will be approximately the size specified. Uses the --output argument as a directory, and writes one file per shard"
    )]
    shard: Option<usize>,

    #[arg(
        long,
        help = "Attribute the facts decoded from each document to a Glean ownership unit named after the document's filepath, as written in src.File. Needed for incremental and ACL-enabled databases"
    )]
    ownership: bool,

    #[arg(
        long,
        help = "Also write the parts of each global symbol (scheme, package, descriptors) as scip.ParsedSymbol, scip.SymbolParts and scip.PartsSymbol facts. The database schema must have these predicates"
    )]
    symbol_parts: bool,
}

#[cfg(feature = "facebook")]
#[cli::main("scip_to_glean", error_logging(user(default_level = "info")))]
async fn main(_fb: FacebookInit, args: BuildJsonArgs) -> Result<cli::ExitCode> {
    build_json(args)?;
    Ok(cli::ExitCode::SUCCESS)
}

#[cfg(not(feature = "facebook"))]
fn main() -> Result<()> {
    env_logger::init();
    let args = BuildJsonArgs::parse();
    build_json(args)
}

fn decode_scip_data(
    env: &mut Env,
    path: &Path,
    default_language: Option<LanguageId>,
    infer_language: bool,
    path_prefix: Option<&str>,
    strip_prefix: Option<&str>,
    source_root: Option<&Path>,
) -> Result<()> {
    info!("Loading documents from {}", path.display());
    let scip_index = read_scip_file(path)
        .with_context(|| format!("Error opening input file {}", path.display()))?;
    let num_docs = scip_index.documents.len();
    info!(
        "Loaded {} {}",
        num_docs,
        if num_docs == 1 {
            "document"
        } else {
            "documents"
        }
    );

    if let Some(metadata) = scip_index.metadata.into_option() {
        env.decode_scip_metadata(metadata);
    }

    let documents = env.drop_excluded_documents(
        scip_index.documents,
        default_language,
        infer_language,
        path_prefix,
        strip_prefix,
    );

    // Pre-pass: register every document's `SymbolInformation.kind` overrides
    // before any document is decoded. Without this, an occurrence in document
    // B referencing a symbol whose kind lives in document A would fall back to
    // the descriptor-derived kind, which conflicts with the authoritative kind
    // emitted when document A is processed — yielding two contradictory
    // `scip.SymbolKind` facts for the same symbol.
    for doc in &documents {
        env.register_kind_overrides_for_doc(
            default_language,
            infer_language,
            path_prefix,
            strip_prefix,
            doc,
        );
    }
    let mut skipped_count: usize = 0;
    for doc in documents {
        let doc_path = doc.relative_path.clone();
        match env.decode_scip_doc(
            default_language,
            infer_language,
            path_prefix,
            strip_prefix,
            source_root,
            doc,
        ) {
            Ok(()) => {}
            Err(e) => {
                warn!("Skipping corrupted SCIP document `{}`: {:#}", doc_path, e);
                skipped_count += 1;
            }
        }
    }

    if skipped_count > 0 {
        info!(
            "Skipped {} of {} documents due to errors",
            skipped_count, num_docs
        );
    }

    if num_docs > 0 && skipped_count * 2 > num_docs {
        return Err(anyhow!(
            "Aborting: {} of {} documents failed (>{} %)",
            skipped_count,
            num_docs,
            50
        ));
    }

    if !scip_index.external_symbols.is_empty() {
        info!(
            "Processing {} external symbols",
            scip_index.external_symbols.len()
        );
        for ext_sym in scip_index.external_symbols {
            env.decode_external_symbol(ext_sym)?;
        }
    }

    Ok(())
}

fn human_size(bytes: u64) -> String {
    const KIB: f64 = 1024.0;
    const MIB: f64 = 1024.0 * KIB;
    const GIB: f64 = 1024.0 * MIB;
    let bytes_f = bytes as f64;
    if bytes_f >= GIB {
        format!("{:.1} GiB", bytes_f / GIB)
    } else if bytes_f >= MIB {
        format!("{:.1} MiB", bytes_f / MIB)
    } else if bytes_f >= KIB {
        format!("{:.1} KiB", bytes_f / KIB)
    } else {
        format!("{} bytes", bytes)
    }
}

/// Converts the SCIP `input` files to Glean facts JSON, written to `output`.
fn build_json(args: BuildJsonArgs) -> Result<()> {
    println!("{:?}", args);
    let default_language = args
        .language
        .as_ref()
        .and_then(|s| LanguageId::new(s).known());

    let excluded_paths = match &args.exclude_path_prefixes {
        Some(path) => ExcludedPaths::read(path)?,
        None => ExcludedPaths::default(),
    };
    let mut env = Env::new(args.ownership, args.symbol_parts, excluded_paths);
    for input in &args.input {
        decode_scip_data(
            &mut env,
            input,
            default_language,
            args.infer_language,
            args.root_prefix.as_deref(),
            args.strip_prefix.as_deref(),
            args.source_root.as_deref(),
        )?;
    }

    let output_facts = env.output();
    let num_facts = output_facts.total_facts_count();
    info!(
        "Found {} {} total",
        num_facts,
        if num_facts == 1 { "fact" } else { "facts" }
    );
    let shards = if let Some(shard_size) = args.shard {
        let shards = output_facts.shard(shard_size);
        // pad the output files for correct numerical sorting
        let padding = shards.len().to_string().len();
        shards
            .into_iter()
            .enumerate()
            .map(|(i, shard)| {
                let output = args
                    .output
                    .join(format!("{:0width$}.json", i, width = padding));
                (output, shard)
            })
            .collect()
    } else {
        vec![(args.output, output_facts)]
    };

    let num_files = shards.len();
    let mut total_bytes: u64 = 0;
    for (file, shard) in shards {
        let write = OpenOptions::new()
            .write(true)
            .create(true)
            .truncate(true)
            .open(&file)
            .with_context(|| format!("Error creating output file {}", file.display()))?;
        let writer = std::io::BufWriter::new(write);

        shard.write(writer)?;
        total_bytes += std::fs::metadata(&file)?.len();
    }
    info!(
        "Wrote {} {} ({})",
        num_files,
        if num_files == 1 { "file" } else { "files" },
        human_size(total_bytes)
    );

    Ok(())
}

#[derive(Serialize, Deserialize, Clone, Eq, PartialEq, Hash)]
#[serde(deny_unknown_fields, rename_all = "camelCase")]
struct ToolInfo {
    tool_args: Vec<String>,
    tool_name: String,
    version: String,
}

#[derive(Serialize, Deserialize, Clone, Eq, PartialEq, Hash)]
#[serde(deny_unknown_fields, rename_all = "camelCase")]
struct GleanRange {
    column_begin: u64,
    column_end: u64,
    line_begin: u64,
    line_end: u64,
}

fn decode_scip_range(range: &[i32]) -> Result<Option<GleanRange>> {
    // Some scip files have invalid ranges, the best we can do is to fix them up to 0 or 1
    // If we don't this will cause integer overflow when we convert to glean facts
    let mut range = match range {
        [] => None,
        [line_begin, column_begin, column_end] => Some(GleanRange {
            line_begin: std::cmp::max(*line_begin + 1, 1) as u64,
            column_begin: std::cmp::max(*column_begin + 1, 1) as u64,
            line_end: std::cmp::max(*line_begin + 1, 1) as u64,
            column_end: std::cmp::max(*column_end, 0) as u64,
        }),
        [line_begin, column_begin, line_end, column_end] => Some(GleanRange {
            line_begin: std::cmp::max(*line_begin + 1, 1) as u64,
            column_begin: std::cmp::max(*column_begin + 1, 1) as u64,
            line_end: std::cmp::max(*line_end + 1, 1) as u64,
            column_end: std::cmp::max(*column_end, 0) as u64,
        }),
        _ => {
            return Err(anyhow!("bad range: {:#?}", range));
        }
    };
    if let Some(ref mut r) = range {
        r.column_end = std::cmp::max(r.column_begin, r.column_end);
    }
    Ok(range)
}

fn read_scip_file(file: &Path) -> Result<Index, Error> {
    let scip_file = File::open(file)?;
    let mut reader = std::io::BufReader::new(scip_file);
    Index::parse_from_reader(&mut reader).context("Failed to deserialize scip file")
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;
    use std::collections::HashSet;

    #[cfg(feature = "facebook")]
    use proto_rust::scip::Document;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::MultiLineRange;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::Occurrence as ScipOccurrence;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::Relationship;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::SingleLineRange;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::SymbolInformation as ScipSymbolInformation;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::SymbolRole as ScipSymbolRole;
    #[cfg(feature = "facebook")]
    use proto_rust::scip::symbol_information;
    use protobuf::Enum;
    use tempfile::NamedTempFile;

    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::Document;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::MultiLineRange;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::Occurrence as ScipOccurrence;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::Relationship;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::SingleLineRange;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::SymbolInformation as ScipSymbolInformation;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::SymbolRole as ScipSymbolRole;
    #[cfg(not(feature = "facebook"))]
    use super::proto::scip::symbol_information;
    use super::*;
    use crate::angle::DescriptorSuffix;
    use crate::angle::SymbolRole;
    use crate::lsif::SymbolKind;

    fn build_args(scip_path: PathBuf, output_path: PathBuf) -> BuildJsonArgs {
        BuildJsonArgs {
            input: vec![scip_path],
            output: output_path,
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        }
    }

    /// Find the kind value emitted for the symbol fact whose key string
    /// contains `symbol_substr`.
    fn find_kind_for_symbol(json: &str, symbol_substr: &str) -> Option<u64> {
        let symbols = find_predicate_facts(json, "scip.Symbol.1")?;
        let kinds = find_predicate_facts(json, "scip.SymbolKind.1")?;
        let symbol_id = symbols.as_array()?.iter().find_map(|f| {
            let key = f["key"].as_str()?;
            if key.contains(symbol_substr) {
                f["id"].as_u64()
            } else {
                None
            }
        })?;
        kinds.as_array()?.iter().find_map(|f| {
            if f["key"]["symbol"].as_u64() == Some(symbol_id) {
                f["key"]["kind"].as_u64()
            } else {
                None
            }
        })
    }

    #[test]
    fn rejects_invalid_exclusion_prefixes() {
        let file = NamedTempFile::new().expect("prefixes");
        for contents in [
            r#"[""]"#,
            r#"["."]"#,
            r#"["tent/.."]"#,
            r#"["/tent"]"#,
            r#"["../tent"]"#,
            r#"["tent\\hidden"]"#,
            r#"{"roots": []}"#,
        ] {
            std::fs::write(file.path(), contents).expect("prefixes fixture");
            assert!(ExcludedPaths::read(file.path()).is_err(), "{contents}");
        }
    }

    #[test]
    fn excludes_only_matching_file_facts() {
        let mut index = Index::new();
        for path in [
            "../tented/excluded.ts",
            "../tented-neighbour/public.ts",
            "/../tented/legacy.ts",
            r"../tented/legacy\name.ts",
        ] {
            let mut doc = Document::new();
            doc.language = "typescript".into();
            doc.relative_path = path.into();
            index.documents.push(doc);
        }
        let mut input = NamedTempFile::new().expect("input");
        let output = NamedTempFile::new().expect("output");
        write_scip_index_full(&mut input, index);
        let convert = |exclusions: Option<&Path>| {
            let mut args = build_args(input.path().into(), output.path().into());
            args.root_prefix = Some("xplat/project/".into());
            args.exclude_path_prefixes = exclusions.map(Path::to_path_buf);
            build_json(args).expect("convert fixture");
            let json = std::fs::read_to_string(output.path()).expect("read facts");
            find_predicate_facts(&json, "src.File.1").expect("file facts")
        };
        let has_file = |facts: &serde_json::Value, path: &str| {
            facts
                .as_array()
                .expect("file facts array")
                .iter()
                .any(|fact| fact["key"] == path)
        };

        let unfiltered = convert(None);
        assert!(has_file(&unfiltered, "xplat/tented/excluded.ts"));
        assert!(has_file(&unfiltered, "xplat/tented/legacy.ts"));
        assert!(has_file(&unfiltered, r"xplat/tented/legacy\name.ts"));
        let prefixes = NamedTempFile::new().expect("prefixes");
        std::fs::write(prefixes.path(), r#"["xplat/tented"]"#).expect("prefixes fixture");
        let filtered = convert(Some(prefixes.path()));
        assert!(!has_file(&filtered, "xplat/tented/excluded.ts"));
        assert!(!has_file(&filtered, "xplat/tented/legacy.ts"));
        assert!(!has_file(&filtered, r"xplat/tented/legacy\name.ts"));
        assert!(has_file(&filtered, "xplat/tented-neighbour/public.ts"));
    }

    #[test]
    fn excludes_file_with_leading_dot() {
        let path = "./tented/source.rs";
        let mut doc = Document::new();
        doc.language = "rust".into();
        doc.relative_path = path.into();
        let mut index = Index::new();
        index.documents.push(doc);
        let mut input = NamedTempFile::new().expect("input");
        let output = NamedTempFile::new().expect("output");
        write_scip_index_full(&mut input, index);
        let args = || build_args(input.path().into(), output.path().into());

        build_json(args()).expect("convert without exclusions");
        let json = std::fs::read_to_string(output.path()).expect("read facts");
        assert_eq!(
            find_predicate_facts(&json, "src.File.1").expect("file facts")[0]["key"],
            path
        );

        let prefixes = NamedTempFile::new().expect("prefixes");
        std::fs::write(prefixes.path(), r#"["tented"]"#).expect("prefixes fixture");
        let mut filtered_args = args();
        filtered_args.exclude_path_prefixes = Some(prefixes.path().into());
        build_json(filtered_args).expect("convert with exclusions");
        let json = std::fs::read_to_string(output.path()).expect("read facts");
        assert!(find_predicate_facts(&json, "src.File.1").is_none());
    }

    #[test]
    fn test_write_blank_scip() {
        let scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: true,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };

        build_json(args).expect("failure building JSON");

        let output_json =
            std::fs::read_to_string(output_json.path()).expect("unable to read output");

        assert_eq!(output_json, "[]\n");
    }

    #[test]
    fn test_write_sharded_scip() {
        let scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json_dir = tempfile::TempDir::new().expect("Unable to create temp dir");

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json_dir.path().to_path_buf(),
            infer_language: true,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: Some(100),
            ownership: false,
            symbol_parts: false,
        };

        build_json(args).expect("failure building JSON");

        let files_in_dir: Vec<_> = std::fs::read_dir(output_json_dir.path())
            .expect("unable to read output directory")
            .collect();
        let file_count = files_in_dir.len();
        assert_eq!(
            file_count, 1,
            "Expected exactly one file in the output directory"
        );

        let output_file_path = files_in_dir[0].as_ref().unwrap().path();
        let output_json = std::fs::read_to_string(output_file_path).expect("unable to read output");

        assert_eq!(output_json, "[]\n");
    }

    #[test]
    fn test_sharded_scip_keeps_all_predicates() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json_dir = tempfile::TempDir::new().expect("unable to create temp dir");

        let mut index = Index::new();
        index.metadata.mut_or_insert_default();
        let mut doc = Document::new();
        doc.relative_path = "test.java".to_string();
        doc.text = "class Foo {}\n".to_string();
        let mut occ = ScipOccurrence::new();
        occ.symbol = "semanticdb maven . . Foo#".to_string();
        occ.range = vec![0, 6, 9];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);
        let mut info = ScipSymbolInformation::new();
        info.symbol = "semanticdb maven . . Foo#".to_string();
        info.display_name = "Foo".to_string();
        info.signature_documentation = Some(signature_document("class Foo")).into();
        doc.symbols.push(info);
        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        let mut args = build_args(
            scip_file.path().to_path_buf(),
            output_json_dir.path().to_path_buf(),
        );
        args.shard = Some(1);
        build_json(args).expect("failure building JSON");

        let shards: Vec<String> = std::fs::read_dir(output_json_dir.path())
            .unwrap()
            .map(|entry| std::fs::read_to_string(entry.unwrap().path()).unwrap())
            .collect();
        for predicate in [
            "src.FileLines.1",
            "scip.DisplayName.1",
            "scip.DisplayNameSymbol.1",
            "scip.SymbolDisplayName.1",
            "scip.SymbolSignature.1",
        ] {
            assert!(
                shards
                    .iter()
                    .any(|json| find_predicate_facts(json, predicate).is_some()),
                "{predicate} missing from every shard"
            );
        }
        assert!(
            shards
                .iter()
                .all(|json| find_predicate_facts(json, "scip.Metadata.1").is_some()),
            "every shard should carry scip.Metadata"
        );
    }

    #[test]
    fn test_symbol_display_name_mirrors_display_name_symbol() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut doc = Document::new();
        doc.relative_path = "test.java".to_string();
        // Two symbols share a display name, and a third has its own.
        for (symbol, display_name, line) in [
            ("semanticdb maven . . a/Foo#", "Foo", 0),
            ("semanticdb maven . . b/Foo#", "Foo", 1),
            ("semanticdb maven . . Bar#", "Bar", 2),
        ] {
            let mut occ = ScipOccurrence::new();
            occ.symbol = symbol.to_string();
            occ.range = vec![line, 6, 9];
            occ.symbol_roles = 1; // Definition
            doc.occurrences.push(occ);
            let mut info = ScipSymbolInformation::new();
            info.symbol = symbol.to_string();
            info.display_name = display_name.to_string();
            doc.symbols.push(info);
        }
        write_scip_index(&mut scip_file, doc);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let pairs = |predicate: &str| -> Vec<(u64, u64)> {
            let mut pairs: Vec<(u64, u64)> = find_predicate_facts(&output, predicate)
                .unwrap_or_else(|| panic!("{predicate} not found"))
                .as_array()
                .expect("facts should be array")
                .iter()
                .map(|fact| {
                    let key = &fact["key"];
                    (
                        key["symbol"].as_u64().expect("symbol should be a fact id"),
                        key["displayName"]
                            .as_u64()
                            .expect("displayName should be a fact id"),
                    )
                })
                .collect();
            pairs.sort();
            pairs
        };
        let symbol_display_names = pairs("scip.SymbolDisplayName.1");
        assert_eq!(symbol_display_names.len(), 3);
        assert_eq!(symbol_display_names, pairs("scip.DisplayNameSymbol.1"));
    }

    /// Helper to create a SCIP index file with a single document
    fn write_scip_index(scip_file: &mut impl std::io::Write, doc: Document) {
        let mut index = Index::new();
        index.documents.push(doc);
        index
            .write_to_writer(scip_file)
            .expect("failed to write SCIP index");
    }

    /// Helper to write a full Index (with documents and external_symbols)
    fn write_scip_index_full(scip_file: &mut impl std::io::Write, index: Index) {
        index
            .write_to_writer(scip_file)
            .expect("failed to write SCIP index");
    }

    fn signature_document(text: &str) -> Document {
        let mut signature = Document::new();
        signature.language = "rust".to_string();
        signature.text = text.to_string();
        signature
    }

    /// Helper to find a predicate's facts array in the output JSON
    fn find_predicate_facts(json: &str, predicate: &str) -> Option<serde_json::Value> {
        let parsed: serde_json::Value =
            serde_json::from_str(json).expect("output is not valid JSON");
        let entries = parsed.as_array().expect("top-level should be array");
        entries
            .iter()
            .find(|entry| entry["predicate"].as_str() == Some(predicate))
            .map(|entry| entry["facts"].clone())
    }

    fn sorted_file_range_line_begins(json: &str) -> Vec<u64> {
        let mut line_begins: Vec<_> = find_predicate_facts(json, "scip.FileRange.1")
            .expect("scip.FileRange.1 not found")
            .as_array()
            .expect("scip.FileRange facts should be array")
            .iter()
            .map(|fact| {
                fact["key"]["range"]["lineBegin"]
                    .as_u64()
                    .expect("lineBegin should be an integer")
            })
            .collect();
        line_begins.sort_unstable();
        line_begins
    }

    #[test]
    fn test_file_lines_from_document_text() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut doc = Document::new();
        doc.relative_path = "test.go".to_string();
        doc.language = "go".to_string();
        doc.text = "package main\n\nfunc main() {\n}\n".to_string();
        write_scip_index(&mut scip_file, doc);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // Verify src.FileLines predicate is present
        let file_lines_facts = find_predicate_facts(&output, "src.FileLines.1")
            .expect("src.FileLines.1 predicate not found in output");
        let facts = file_lines_facts.as_array().expect("facts should be array");
        assert_eq!(facts.len(), 1, "expected exactly one FileLines fact");

        let fact = &facts[0]["key"];
        // "package main\n" = 13, "\n" = 1, "func main() {\n" = 14, "}\n" = 2
        let lengths: Vec<u64> = fact["lengths"]
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v.as_u64().unwrap())
            .collect();
        assert_eq!(lengths, vec![13, 1, 14, 2]);
        assert_eq!(fact["endsInNewline"], true);
        assert_eq!(fact["hasUnicodeOrTabs"], false);
    }

    #[test]
    fn test_file_lines_from_source_root() {
        let source_dir = tempfile::TempDir::new().expect("unable to create temp dir");
        let source_file_path = source_dir.path().join("hello.go");
        std::fs::write(&source_file_path, "package hello\n\tfmt.Println()\n")
            .expect("failed to write source file");

        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        // Document with no text — FileLines should come from disk via source_root
        let mut doc = Document::new();
        doc.relative_path = "hello.go".to_string();
        doc.language = "go".to_string();
        write_scip_index(&mut scip_file, doc);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: Some(source_dir.path().to_path_buf()),
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let file_lines_facts = find_predicate_facts(&output, "src.FileLines.1")
            .expect("src.FileLines.1 predicate not found in output");
        let facts = file_lines_facts.as_array().expect("facts should be array");
        assert_eq!(facts.len(), 1, "expected exactly one FileLines fact");

        let fact = &facts[0]["key"];
        // "package hello\n" = 14, "\tfmt.Println()\n" = 15
        let lengths: Vec<u64> = fact["lengths"]
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v.as_u64().unwrap())
            .collect();
        assert_eq!(lengths, vec![14, 15]);
        assert_eq!(fact["endsInNewline"], true);
        assert_eq!(fact["hasUnicodeOrTabs"], true); // has tab character
    }

    #[test]
    fn test_no_file_lines_without_source_root_or_text() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        // Document with no text and no source_root — no FileLines should be emitted
        let mut doc = Document::new();
        doc.relative_path = "test.go".to_string();
        doc.language = "go".to_string();
        write_scip_index(&mut scip_file, doc);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // src.FileLines should NOT be present
        assert!(
            find_predicate_facts(&output, "src.FileLines.1").is_none(),
            "src.FileLines should not be emitted without source_root or document text"
        );
    }

    #[test]
    fn test_go_line_directives_remap_virtual_ranges_to_physical_lines() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut doc = Document::new();
        doc.relative_path = "generated.go".to_string();
        doc.language = "go".to_string();
        doc.text = [
            "// Code generated by a parser generator. DO NOT EDIT.\n",
            "\n",
            "//line original.y:3\n",
            "func fromOriginal() {}\n",
            "\n",
            "//line parser:1\n",
            "type parserHelper int\n",
            "\n",
            "func fromParser() {}\n",
        ]
        .concat();

        let mut original_occ = ScipOccurrence::new();
        original_occ.symbol = "scip-go gomod . . `generated`/fromOriginal().".to_string();
        original_occ.range = vec![2, 0, 0];
        original_occ.enclosing_range = vec![2, 0, 2, 22];
        original_occ.symbol_roles = 1; // Definition
        doc.occurrences.push(original_occ);

        let mut parser_occ = ScipOccurrence::new();
        parser_occ.symbol = "scip-go gomod . . `generated`/fromParser().".to_string();
        parser_occ.range = vec![2, 0, 0];
        parser_occ.enclosing_range = vec![2, 0, 2, 20];
        parser_occ.symbol_roles = 1; // Definition
        doc.occurrences.push(parser_occ);

        write_scip_index(&mut scip_file, doc);
        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        assert_eq!(
            sorted_file_range_line_begins(&output),
            vec![4, 4, 9, 9],
            "both symbols reported virtual line 3, but FileRange facts should use their physical generated.go lines"
        );
    }

    #[test]
    fn test_typed_range_decoded_when_flat_range_empty() {
        // A newer indexer sets only the typed range (single_line_range /
        // multi_line_range) and leaves the deprecated flat `range` empty. The
        // encoder must decode the typed form instead of panicking.
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut doc = Document::new();
        doc.relative_path = "typed.go".to_string();
        doc.language = "go".to_string();
        doc.text = [
            "package p\n",          // line 0
            "\n",                   // line 1
            "var singleLine = 0\n", // line 2
            "var multiLine = 0\n",  // line 3
        ]
        .concat();

        // Occurrence carrying ONLY a single-line typed range (empty `range`).
        let mut single = ScipOccurrence::new();
        single.symbol = "scip-go gomod . . `p`/singleLine.".to_string();
        single.symbol_roles = 1; // Definition
        let mut slr = SingleLineRange::new();
        slr.line = 2;
        slr.start_character = 4;
        slr.end_character = 14;
        single.set_single_line_range(slr);
        doc.occurrences.push(single);

        // Occurrence carrying ONLY a multi-line typed range (empty `range`).
        let mut multi = ScipOccurrence::new();
        multi.symbol = "scip-go gomod . . `p`/multiLine.".to_string();
        multi.symbol_roles = 1; // Definition
        let mut mlr = MultiLineRange::new();
        mlr.start_line = 3;
        mlr.start_character = 4;
        mlr.end_line = 3;
        mlr.end_character = 13;
        multi.set_multi_line_range(mlr);
        doc.occurrences.push(multi);

        write_scip_index(&mut scip_file, doc);
        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // decode_scip_range converts 0-based SCIP lines to 1-based, so the typed
        // ranges on lines 2 and 3 must yield FileRange facts at lineBegin 3 and 4.
        assert_eq!(
            sorted_file_range_line_begins(&output),
            vec![3, 4],
            "typed single_line_range/multi_line_range must decode to FileRange facts even with an empty deprecated `range`"
        );
    }

    #[test]
    fn test_external_symbols_create_symbol_and_documentation() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // Add a document with a reference to an external symbol
        let mut doc = Document::new();
        doc.relative_path = "test.java".to_string();
        doc.language = "java".to_string();
        index.documents.push(doc);

        // Add an external symbol with documentation
        let mut ext_sym = ScipSymbolInformation::new();
        ext_sym.symbol = "semanticdb maven . . android/os/PowerManager#".to_string();
        ext_sym.documentation = vec!["Controls the power state of the device.".to_string()];
        ext_sym.display_name = "PowerManager".to_string();
        index.external_symbols.push(ext_sym);

        write_scip_index_full(&mut scip_file, index);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // Verify the external symbol was created
        let symbol_facts = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 predicate not found");
        let symbols = symbol_facts.as_array().expect("facts should be array");
        let has_pm = symbols.iter().any(|f| {
            f["key"]
                .as_str()
                .is_some_and(|s| s.contains("PowerManager"))
        });
        assert!(has_pm, "Expected PowerManager symbol fact");

        // Verify documentation was attached
        let doc_facts = find_predicate_facts(&output, "scip.Documentation.1")
            .expect("scip.Documentation.1 predicate not found");
        let docs = doc_facts.as_array().expect("facts should be array");
        let has_doc = docs
            .iter()
            .any(|f| f["key"].as_str().is_some_and(|s| s.contains("power state")));
        assert!(has_doc, "Expected documentation for external symbol");

        // Verify display name was created
        let dn_facts = find_predicate_facts(&output, "scip.DisplayName.1")
            .expect("scip.DisplayName.1 predicate not found");
        let dns = dn_facts.as_array().expect("facts should be array");
        let has_dn = dns
            .iter()
            .any(|f| f["key"].as_str().is_some_and(|s| s == "PowerManager"));
        assert!(has_dn, "Expected display name for external symbol");
    }

    #[test]
    fn test_external_symbols_empty_symbol_skipped() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // Add an external symbol with an empty symbol string (should be skipped)
        let ext_sym = ScipSymbolInformation::new();
        index.external_symbols.push(ext_sym);

        write_scip_index_full(&mut scip_file, index);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // No symbols should have been created
        assert!(
            find_predicate_facts(&output, "scip.Symbol.1").is_none(),
            "No symbols should be created for empty external symbol"
        );
    }

    #[test]
    fn test_external_symbols_dedup_with_occurrence() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // Add a document with an occurrence referencing an external symbol
        let mut doc = Document::new();
        doc.relative_path = "test.java".to_string();
        doc.language = "java".to_string();

        let mut occ = ScipOccurrence::new();
        occ.symbol = "semanticdb maven . . android/os/PowerManager#".to_string();
        occ.range = vec![10, 5, 17]; // line 10, col 5-17
        occ.symbol_roles = 0; // reference, not definition
        doc.occurrences.push(occ);

        index.documents.push(doc);

        // Also add the same symbol as an external symbol with documentation
        let mut ext_sym = ScipSymbolInformation::new();
        ext_sym.symbol = "semanticdb maven . . android/os/PowerManager#".to_string();
        ext_sym.documentation = vec!["Controls the power state.".to_string()];
        index.external_symbols.push(ext_sym);

        write_scip_index_full(&mut scip_file, index);

        let args = BuildJsonArgs {
            input: vec![scip_file.path().to_path_buf()],
            output: output_json.path().to_path_buf(),
            infer_language: false,
            language: None,
            root_prefix: None,
            strip_prefix: None,
            source_root: None,
            exclude_path_prefixes: None,
            shard: None,
            ownership: false,
            symbol_parts: false,
        };
        build_json(args).expect("failure building JSON");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // The symbol should exist exactly once (deduped)
        let symbol_facts = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 predicate not found");
        let symbols = symbol_facts.as_array().expect("facts should be array");
        let pm_count = symbols
            .iter()
            .filter(|f| {
                f["key"]
                    .as_str()
                    .is_some_and(|s| s.contains("PowerManager"))
            })
            .count();
        assert_eq!(
            pm_count, 1,
            "PowerManager symbol should appear exactly once"
        );

        // There should be a reference
        let ref_facts = find_predicate_facts(&output, "scip.Reference.1")
            .expect("scip.Reference.1 predicate not found");
        assert!(
            !ref_facts.as_array().unwrap().is_empty(),
            "Expected at least one reference"
        );

        // Documentation from external_symbols should still be attached
        let doc_facts = find_predicate_facts(&output, "scip.Documentation.1")
            .expect("scip.Documentation.1 predicate not found");
        let docs = doc_facts.as_array().expect("facts should be array");
        let has_doc = docs
            .iter()
            .any(|f| f["key"].as_str().is_some_and(|s| s.contains("power state")));
        assert!(has_doc, "Expected documentation from external_symbols");
    }

    #[test]
    fn test_signature_documentation_becomes_symbol_signature() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut doc = Document::new();
        doc.relative_path = "lib.rs".to_string();
        doc.language = "rust".to_string();
        let symbols = [
            ("rust-analyzer cargo foo 0.1.0 read().", 0),
            ("rust-analyzer cargo foo 0.1.0 undocumented().", 1),
            ("rust-analyzer cargo foo 0.1.0 blank().", 2),
        ];
        for (symbol, line) in symbols {
            let mut occ = ScipOccurrence::new();
            occ.symbol = symbol.to_string();
            occ.range = vec![line, 0, 4];
            occ.symbol_roles = 1; // Definition
            doc.occurrences.push(occ);
        }

        let mut read = ScipSymbolInformation::new();
        read.symbol = symbols[0].0.to_string();
        read.documentation = vec!["Reads the value.".to_string()];
        read.signature_documentation = Some(signature_document(
            "pub unsafe fn read<T>(src: *const T) -> T",
        ))
        .into();
        doc.symbols.push(read);

        let mut undocumented = ScipSymbolInformation::new();
        undocumented.symbol = symbols[1].0.to_string();
        undocumented.documentation = vec!["Has docs but no signature.".to_string()];
        doc.symbols.push(undocumented);

        let mut blank = ScipSymbolInformation::new();
        blank.symbol = symbols[2].0.to_string();
        blank.signature_documentation = Some(signature_document("  ")).into();
        doc.symbols.push(blank);

        write_scip_index(&mut scip_file, doc);
        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let symbol_ids: HashMap<u64, String> = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 not found")
            .as_array()
            .expect("facts should be array")
            .iter()
            .map(|f| (f["id"].as_u64().unwrap(), f["key"].to_string()))
            .collect();
        let docs: HashMap<u64, String> = find_predicate_facts(&output, "scip.Documentation.1")
            .expect("scip.Documentation.1 not found")
            .as_array()
            .expect("facts should be array")
            .iter()
            .map(|f| {
                (
                    f["id"].as_u64().unwrap(),
                    f["key"].as_str().unwrap().to_string(),
                )
            })
            .collect();
        let signatures: Vec<(String, String)> =
            find_predicate_facts(&output, "scip.SymbolSignature.1")
                .expect("scip.SymbolSignature.1 not found")
                .as_array()
                .expect("facts should be array")
                .iter()
                .map(|f| {
                    let symbol = &symbol_ids[&f["key"]["symbol"].as_u64().unwrap()];
                    let signature = &docs[&f["key"]["signature"].as_u64().unwrap()];
                    (symbol.clone(), signature.clone())
                })
                .collect();

        // Only `read` has a non-blank signature; the doc comment of
        // `undocumented` must not be mistaken for one.
        assert_eq!(signatures.len(), 1, "got {signatures:?}");
        let (symbol, signature) = &signatures[0];
        assert!(symbol.contains("read()"), "got {symbol}");
        assert_eq!(signature, "pub unsafe fn read<T>(src: *const T) -> T");
    }

    /// A Go-style global symbol whose `info.kind = Constant` is emitted as
    /// `SkConstant`, overriding the descriptor-derived `SkVariable` that the
    /// Term suffix `.` would otherwise produce. This is the bug that
    /// previously caused all Go consts to be misclassified as variables.
    #[test]
    fn test_symbol_kind_global_const_overrides_variable() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let global_const = "scip-go gomod sg/initial 0.1.test `sg/initial`/MY_THING.";

        let mut occ = ScipOccurrence::new();
        occ.symbol = global_const.to_string();
        occ.range = vec![3, 6, 14];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        let mut info = ScipSymbolInformation::new();
        info.symbol = global_const.to_string();
        info.kind = symbol_information::Kind::Constant.into();
        doc.symbols.push(info);

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "MY_THING")
            .expect("expected scip.SymbolKind for MY_THING");
        assert_eq!(
            kind,
            SymbolKind::SkConstant as u64,
            "Go const should be SkConstant, got {kind}"
        );
    }

    /// Without `info.kind`, a global Term-suffix symbol falls back to the
    /// descriptor-derived `SkVariable`. Pins the existing behavior so a
    /// future change to the override map can't silently change it.
    #[test]
    fn test_symbol_kind_global_term_defaults_to_variable() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let global_var = "scip-go gomod sg/initial 0.1.test `sg/initial`/initFunctions.";

        let mut occ = ScipOccurrence::new();
        occ.symbol = global_var.to_string();
        occ.range = vec![10, 4, 17];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "initFunctions")
            .expect("expected scip.SymbolKind for initFunctions");
        assert_eq!(
            kind,
            SymbolKind::SkVariable as u64,
            "Term-suffix global without info.kind should remain SkVariable, got {kind}"
        );
    }

    /// Local symbols have no descriptor-derived kind. The kind override map
    /// must still apply, so a local with `info.kind = Constant` becomes
    /// SkConstant rather than the SkVariable default.
    #[test]
    fn test_symbol_kind_local_const_override() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let local_sym = "local 0";

        let mut occ = ScipOccurrence::new();
        occ.symbol = local_sym.to_string();
        occ.range = vec![5, 8, 16];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        let mut info = ScipSymbolInformation::new();
        info.symbol = local_sym.to_string();
        info.kind = symbol_information::Kind::Constant.into();
        doc.symbols.push(info);

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // Local symbols are namespaced by file path in the symbol fact key.
        let kind = find_kind_for_symbol(&output, "local 0")
            .expect("expected scip.SymbolKind for local symbol");
        assert_eq!(
            kind,
            SymbolKind::SkConstant as u64,
            "Local with info.kind=Constant should be SkConstant, got {kind}"
        );
    }

    /// Pin the prior behavior for locals: with no `info.kind`, the local
    /// path falls back to its `SkVariable` default. Pairs with
    /// `test_symbol_kind_local_const_override` so the diff between the two
    /// shows exactly what the override mechanism changes.
    #[test]
    fn test_symbol_kind_local_no_info_defaults_to_variable() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let local_sym = "local 0";

        let mut occ = ScipOccurrence::new();
        occ.symbol = local_sym.to_string();
        occ.range = vec![5, 8, 16];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        // No SymbolInformation entry — exercises the fallback path.

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "local 0")
            .expect("expected scip.SymbolKind for local symbol");
        assert_eq!(
            kind,
            SymbolKind::SkVariable as u64,
            "Local without info.kind should default to SkVariable, got {kind}"
        );
    }

    /// Symmetric "before" test for globals: when `info.kind = Variable` is set
    /// explicitly, the result still maps to `SkVariable` (same as the
    /// descriptor would have produced). Proves the override mechanism honors
    /// upstream agreement, not just upstream disagreement — i.e., we are
    /// reading `info.kind` rather than only triggering when it differs from
    /// the descriptor.
    #[test]
    fn test_symbol_kind_global_explicit_variable_kind() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let global_var = "scip-go gomod sg/initial 0.1.test `sg/initial`/initFunctions.";

        let mut occ = ScipOccurrence::new();
        occ.symbol = global_var.to_string();
        occ.range = vec![10, 4, 17];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        let mut info = ScipSymbolInformation::new();
        info.symbol = global_var.to_string();
        info.kind = symbol_information::Kind::Variable.into();
        doc.symbols.push(info);

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "initFunctions")
            .expect("expected scip.SymbolKind for initFunctions");
        assert_eq!(
            kind,
            SymbolKind::SkVariable as u64,
            "Term symbol with info.kind=Variable should be SkVariable, got {kind}"
        );
    }

    /// Narrowed-mapping boundary: an `info.kind` value outside the narrowed
    /// override set (e.g. `Macro`) on a Term-suffix symbol must fall back to
    /// the descriptor-derived kind (`SkVariable`) rather than producing
    /// `SkUnknown` or refusing to emit a kind. Pins the design choice that
    /// the override is *additive*, not *replacing*.
    #[test]
    fn test_symbol_kind_unrecognized_kind_falls_back_to_descriptor() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "initial/toplevel_decls.go".to_string();
        doc.language = "go".to_string();

        let global_sym = "scip-go gomod sg/initial 0.1.test `sg/initial`/notMappedKind.";

        let mut occ = ScipOccurrence::new();
        occ.symbol = global_sym.to_string();
        occ.range = vec![20, 4, 17];
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);

        let mut info = ScipSymbolInformation::new();
        info.symbol = global_sym.to_string();
        // `Macro` is outside the narrowed override set, so it is not mapped
        // and falls through to the descriptor-derived kind.
        info.kind = symbol_information::Kind::Macro.into();
        doc.symbols.push(info);

        index.documents.push(doc);
        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "notMappedKind")
            .expect("expected scip.SymbolKind for notMappedKind");
        assert_eq!(
            kind,
            SymbolKind::SkVariable as u64,
            "Unmapped info.kind should fall back to descriptor SkVariable, got {kind}"
        );
    }

    /// External symbols (no occurrence) with `info.kind = Constant` should
    /// be emitted as SkConstant. Covers the `decode_external_symbol` path,
    /// which has its own kind-resolution branch separate from occurrences.
    #[test]
    fn test_symbol_kind_external_const() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // Need at least one document so processing runs.
        let mut doc = Document::new();
        doc.relative_path = "test.go".to_string();
        doc.language = "go".to_string();
        index.documents.push(doc);

        let external_const =
            "scip-go gomod golang.org/x/example 1.0.0 `golang.org/x/example`/SomeConst.";
        let mut ext = ScipSymbolInformation::new();
        ext.symbol = external_const.to_string();
        ext.kind = symbol_information::Kind::Constant.into();
        index.external_symbols.push(ext);

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "SomeConst")
            .expect("expected scip.SymbolKind for external SomeConst");
        assert_eq!(
            kind,
            SymbolKind::SkConstant as u64,
            "External const should be SkConstant, got {kind}"
        );
    }

    /// Pin the prior behavior for externals: with no `info.kind`, the
    /// external symbol path falls back to the descriptor-derived kind. Pairs
    /// with `test_symbol_kind_external_const` so the diff between the two
    /// shows exactly what the override mechanism changes for externals.
    #[test]
    fn test_symbol_kind_external_no_info_uses_descriptor() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // Need at least one document so processing runs.
        let mut doc = Document::new();
        doc.relative_path = "test.go".to_string();
        doc.language = "go".to_string();
        index.documents.push(doc);

        let external_term =
            "scip-go gomod golang.org/x/example 1.0.0 `golang.org/x/example`/SomeTerm.";
        let mut ext = ScipSymbolInformation::new();
        ext.symbol = external_term.to_string();
        // No `kind` set — exercise the fallback path.
        index.external_symbols.push(ext);

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kind = find_kind_for_symbol(&output, "SomeTerm")
            .expect("expected scip.SymbolKind for external SomeTerm");
        assert_eq!(
            kind,
            SymbolKind::SkVariable as u64,
            "External Term symbol without info.kind should fall back to SkVariable, got {kind}"
        );
    }

    /// Collect every distinct kind value emitted for the symbol fact whose key
    /// string contains `symbol_substr`. Mirrors `find_kind_for_symbol` but
    /// returns all kinds, sorted and deduplicated, so tests can pin cases
    /// where the same symbol receives more than one kind value across the
    /// pipeline.
    fn find_all_kinds_for_symbol(json: &str, symbol_substr: &str) -> Vec<u64> {
        let symbols =
            find_predicate_facts(json, "scip.Symbol.1").expect("scip.Symbol.1 not found in output");
        let kinds = find_predicate_facts(json, "scip.SymbolKind.1")
            .expect("scip.SymbolKind.1 not found in output");
        let symbol_id = symbols
            .as_array()
            .expect("symbol facts should be array")
            .iter()
            .find_map(|f| {
                let key = f["key"].as_str()?;
                if key.contains(symbol_substr) {
                    f["id"].as_u64()
                } else {
                    None
                }
            })
            .unwrap_or_else(|| panic!("no Symbol fact whose key contains {symbol_substr:?}"));
        let mut out: Vec<u64> = kinds
            .as_array()
            .expect("symbolkind facts should be array")
            .iter()
            .filter_map(|f| {
                if f["key"]["symbol"].as_u64() == Some(symbol_id) {
                    f["key"]["kind"].as_u64()
                } else {
                    None
                }
            })
            .collect();
        out.sort_unstable();
        out.dedup();
        out
    }

    /// Cross-document `SymbolInformation.kind` overrides must apply uniformly:
    /// a global symbol defined in document A with `info.kind = Constant` and
    /// referenced from a second document B should produce a *single*
    /// `SymbolKind` fact (`SkConstant`) for that symbol, not one fact per
    /// document. Pre-`Env::kind_overrides`, doc B's reference fell back to the
    /// descriptor-derived `SkVariable` and the symbol ended up with two
    /// contradictory kind facts — see the matching pinning test that landed
    /// in D102345695 immediately below this commit, which expects the
    /// pre-override `vec![SkVariable]` and is flipped here to `vec![SkConstant]`
    /// in lockstep with the implementation change.
    #[test]
    fn test_symbol_kind_cross_doc_constant_uses_global_override() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let global_const = "scip-rust cargo crate_a 0.0.0 `crate_a`/SHARED.";

        let mut index = Index::new();

        // Doc A defines SHARED and registers info.kind = Constant.
        let mut doc_a = Document::new();
        doc_a.relative_path = "crate_a.rs".to_string();
        doc_a.language = "rust".to_string();
        let mut def_occ = ScipOccurrence::new();
        def_occ.symbol = global_const.to_string();
        def_occ.range = vec![1, 0, 12];
        def_occ.symbol_roles = 1; // Definition
        doc_a.occurrences.push(def_occ);
        let mut info = ScipSymbolInformation::new();
        info.symbol = global_const.to_string();
        info.kind = symbol_information::Kind::Constant.into();
        doc_a.symbols.push(info);
        index.documents.push(doc_a);

        // Doc B only references SHARED — no SymbolInformation entry. The
        // override must still apply to its reference because the pre-pass
        // populated `Env::kind_overrides` from every document up front.
        let mut doc_b = Document::new();
        doc_b.relative_path = "crate_b.rs".to_string();
        doc_b.language = "rust".to_string();
        let mut ref_occ = ScipOccurrence::new();
        ref_occ.symbol = global_const.to_string();
        ref_occ.range = vec![3, 4, 16];
        ref_occ.symbol_roles = 0; // Reference
        doc_b.occurrences.push(ref_occ);
        index.documents.push(doc_b);

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let kinds = find_all_kinds_for_symbol(&output, "SHARED");
        assert_eq!(
            kinds,
            vec![SymbolKind::SkConstant as u64],
            "Cross-doc constant should emit a single SkConstant fact: doc_b's \
             reference must see the kind override registered from doc_a, not \
             fall back to the descriptor-derived SkVariable."
        );
    }

    #[test]
    fn test_same_path_documents_merge_occurrences() {
        // SCIP allows multiple Documents to share the same `relative_path`;
        // indexers may split a single file's data across multiple Documents
        // to stay under protobuf's 2 GB serialization limit (in particular,
        // writeScipIndexChunks in fbcode/swift_devx/glean-indexer/scip/SCIPExporter.cpp).
        // This test pins down that the consumer merges them: src.File and
        // src.FileLines are emitted once, but every Document's occurrences
        // contribute scip.FileRange facts.
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // First Document: carries the file text + first occurrence.
        let mut doc_first = Document::new();
        doc_first.relative_path = "shared.swift".to_string();
        doc_first.language = "swift".to_string();
        doc_first.text = "let a = 1\nlet b = 2\n".to_string();
        let mut occ_first = ScipOccurrence::new();
        occ_first.symbol = "scip-swift . . . `shared`/a.".to_string();
        occ_first.range = vec![0, 4, 5];
        occ_first.symbol_roles = 1; // Definition
        doc_first.occurrences.push(occ_first);
        index.documents.push(doc_first);

        // Second Document: same path, second occurrence (no text -- the
        // file metadata was already emitted from the first Document).
        let mut doc_second = Document::new();
        doc_second.relative_path = "shared.swift".to_string();
        doc_second.language = "swift".to_string();
        let mut occ_second = ScipOccurrence::new();
        occ_second.symbol = "scip-swift . . . `shared`/b.".to_string();
        occ_second.range = vec![1, 4, 5];
        occ_second.symbol_roles = 1; // Definition
        doc_second.occurrences.push(occ_second);
        index.documents.push(doc_second);

        write_scip_index_full(&mut scip_file, index);
        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // src.File should be emitted exactly once -- the second same-path
        // Document must NOT register a new src.File fact.
        let src_files = find_predicate_facts(&output, "src.File.1")
            .expect("src.File.1 not found")
            .as_array()
            .expect("src.File facts should be array")
            .len();
        assert_eq!(
            src_files, 1,
            "expected exactly one src.File fact, got {}",
            src_files
        );

        // src.FileLines is per-file metadata -- also exactly once.
        let file_lines = find_predicate_facts(&output, "src.FileLines.1")
            .expect("src.FileLines.1 not found")
            .as_array()
            .expect("src.FileLines facts should be array")
            .len();
        assert_eq!(
            file_lines, 1,
            "expected exactly one src.FileLines fact, got {}",
            file_lines
        );

        // Both occurrences must contribute to scip.FileRange. Without merge
        // semantics, the second Document's occurrence would be silently
        // dropped and we would see only one FileRange.
        let file_ranges = find_predicate_facts(&output, "scip.FileRange.1")
            .expect("scip.FileRange.1 not found")
            .as_array()
            .expect("scip.FileRange facts should be array")
            .len();
        assert_eq!(
            file_ranges, 2,
            "expected one scip.FileRange per occurrence across both Documents, got {}",
            file_ranges
        );

        // Both symbols should be present -- one from each Document.
        let symbols = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 not found")
            .as_array()
            .expect("scip.Symbol facts should be array")
            .len();
        assert_eq!(
            symbols, 2,
            "expected one scip.Symbol per Document, got {}",
            symbols
        );
    }

    #[test]
    fn test_same_path_documents_merge_n_way() {
        // Merge must be n-way -- when an indexer splits a single file across
        // four sibling Documents (rare but legal: writeScipIndexChunks may
        // chain multiple continuation pieces for very large files), the
        // consumer must still emit exactly one src.File and contribute every
        // occurrence.
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();

        // First doc carries text + first occurrence.
        let mut first = Document::new();
        first.relative_path = "huge.swift".to_string();
        first.language = "swift".to_string();
        first.text = "let a = 1\nlet b = 2\nlet c = 3\nlet d = 4\n".to_string();
        let mut occ0 = ScipOccurrence::new();
        occ0.symbol = "scip-swift . . . `huge`/a.".to_string();
        occ0.range = vec![0, 4, 5];
        occ0.symbol_roles = 1;
        first.occurrences.push(occ0);
        index.documents.push(first);

        // Three continuation docs, one occurrence each, no metadata.
        for (i, name) in [(1, "b"), (2, "c"), (3, "d")] {
            let mut cont = Document::new();
            cont.relative_path = "huge.swift".to_string();
            cont.language = "swift".to_string();
            let mut occ = ScipOccurrence::new();
            occ.symbol = format!("scip-swift . . . `huge`/{}.", name);
            occ.range = vec![i, 4, 5];
            occ.symbol_roles = 1;
            cont.occurrences.push(occ);
            index.documents.push(cont);
        }

        write_scip_index_full(&mut scip_file, index);
        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("failure building JSON");
        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // Exactly one src.File despite four same-path Documents.
        let src_files = find_predicate_facts(&output, "src.File.1")
            .expect("src.File.1 not found")
            .as_array()
            .expect("src.File facts should be array")
            .len();
        assert_eq!(src_files, 1, "n-way merge must dedupe src.File");

        // Exactly one src.FileLines (per-file metadata, only first doc has text).
        let file_lines = find_predicate_facts(&output, "src.FileLines.1")
            .expect("src.FileLines.1 not found")
            .as_array()
            .expect("src.FileLines facts should be array")
            .len();
        assert_eq!(
            file_lines, 1,
            "src.FileLines comes from the first doc only and must not be duplicated"
        );

        // Every occurrence across all four Documents must contribute.
        let file_ranges = find_predicate_facts(&output, "scip.FileRange.1")
            .expect("scip.FileRange.1 not found")
            .as_array()
            .expect("scip.FileRange facts should be array")
            .len();
        assert_eq!(
            file_ranges, 4,
            "expected one scip.FileRange per occurrence across 4 Documents, got {}",
            file_ranges
        );

        let symbols = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 not found")
            .as_array()
            .expect("scip.Symbol facts should be array")
            .len();
        assert_eq!(
            symbols, 4,
            "expected one scip.Symbol per Document, got {}",
            symbols
        );
    }

    /// Helper to create a valid SCIP document with a single definition occurrence.
    fn make_valid_doc(path: &str, symbol: &str) -> Document {
        let mut doc = Document::new();
        doc.relative_path = path.to_string();
        doc.language = "go".to_string();
        let mut occ = ScipOccurrence::new();
        occ.symbol = symbol.to_string();
        occ.range = vec![0, 0, 10]; // valid 3-element range
        occ.symbol_roles = 1; // Definition
        doc.occurrences.push(occ);
        doc
    }

    fn implementation(symbol: &str, target: &str) -> ScipSymbolInformation {
        let mut info = ScipSymbolInformation::new();
        info.symbol = symbol.into();
        info.relationships.push(Relationship {
            symbol: target.into(),
            is_implementation: true,
            ..Default::default()
        });
        info
    }

    // Compare resolved names and ownership, not the order-dependent fact IDs.
    fn implementation_edges(index: Index) -> Vec<(String, String, String)> {
        let mut input = NamedTempFile::new().expect("input");
        let output = NamedTempFile::new().expect("output");
        write_scip_index_full(&mut input, index);
        let mut args = build_args(input.path().into(), output.path().into());
        args.ownership = true;
        build_json(args).expect("convert");
        let batches: Vec<serde_json::Value> =
            serde_json::from_reader(File::open(output.path()).expect("open facts"))
                .expect("parse facts");
        let mut names = HashMap::new();
        let mut edges = Vec::new();
        for batch in &batches {
            for fact in batch["facts"].as_array().expect("facts") {
                let key = &fact["key"];
                match batch["predicate"].as_str() {
                    Some("scip.Symbol.1") => {
                        names.insert(
                            fact["id"].as_u64().expect("id"),
                            key.as_str().expect("symbol"),
                        );
                    }
                    Some("scip.IsImplementation.1") => edges.push((
                        names[&key["symbol"].as_u64().expect("source")].to_owned(),
                        names[&key["implemented"].as_u64().expect("target")].to_owned(),
                        batch["unit"].as_str().expect("unit").to_owned(),
                    )),
                    _ => {}
                }
            }
        }
        edges.sort();
        edges
    }

    #[test]
    fn implementation_edges_are_independent_of_document_order() {
        let source = "scip-test pkg . . Child#";
        let target = "scip-test pkg . . Parent#";
        let mut child = make_valid_doc("child", source);
        let mut parent = make_valid_doc("parent", target);
        child.language.clear();
        parent.language.clear();
        child.symbols.push(implementation(source, target));
        child
            .symbols
            .push(implementation(source, "scip-test pkg . . Missing#"));
        for documents in [vec![child.clone(), parent.clone()], vec![parent, child]] {
            let mut index = Index::new();
            index.documents = documents;
            assert_eq!(
                implementation_edges(index),
                vec![(source.into(), target.into(), "child".into())]
            );
        }
    }

    #[test]
    fn implementation_edges_resolve_late_sources_and_external_symbols() {
        let child = "scip-test pkg . . Child#";
        let parent = "scip-test pkg . . Parent#";
        let root = "scip-test pkg . . Root#";
        let mut index = Index::new();
        let mut doc = Document::new();
        doc.relative_path = "metadata".into();
        doc.symbols.push(implementation(child, parent));
        index.documents = vec![doc, make_valid_doc("definition", child)];
        index.external_symbols.push(implementation(parent, root));
        let mut external = ScipSymbolInformation::new();
        external.symbol = root.into();
        index.external_symbols.push(external);
        assert_eq!(
            implementation_edges(index),
            vec![
                (child.into(), parent.into(), "metadata".into()),
                (parent.into(), root.into(), "none".into()),
            ]
        );
    }

    /// Helper to create a corrupted SCIP document whose occurrence has an
    /// invalid range (1 element), which triggers `Err` from `decode_scip_doc`.
    fn make_corrupted_doc(path: &str) -> Document {
        let mut doc = Document::new();
        doc.relative_path = path.to_string();
        doc.language = "go".to_string();
        let mut occ = ScipOccurrence::new();
        occ.symbol = "scip-go gomod pkg 1.0 `pkg`/Bad.".to_string();
        occ.range = vec![42]; // 1 element — invalid range
        doc.occurrences.push(occ);
        doc
    }

    /// A single corrupted document must not abort the entire conversion.
    /// Facts from the valid document should still be emitted.
    #[test]
    fn test_error_isolation_skips_corrupted_document() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        index.documents.push(make_valid_doc(
            "good.go",
            "scip-go gomod pkg 1.0 `pkg`/Good.",
        ));
        index.documents.push(make_corrupted_doc("bad.go"));

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("build_json should succeed despite one corrupted document");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        // The valid document's symbol should still be present.
        let symbol_facts = find_predicate_facts(&output, "scip.Symbol.1")
            .expect("scip.Symbol.1 not found — valid document facts were lost");
        let symbols = symbol_facts.as_array().expect("facts should be array");
        let has_good = symbols
            .iter()
            .any(|f| f["key"].as_str().is_some_and(|s| s.contains("Good")));
        assert!(
            has_good,
            "Valid document's symbol should be emitted despite corrupted sibling"
        );
    }

    /// When more than 50% of documents are corrupted, the converter should
    /// return an error — something is fundamentally wrong with the input.
    #[test]
    fn test_error_isolation_fails_above_50_percent() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        // 1 valid, 2 corrupted → 66% failure rate
        index
            .documents
            .push(make_valid_doc("good.go", "scip-go gomod pkg 1.0 `pkg`/Ok."));
        index.documents.push(make_corrupted_doc("bad1.go"));
        index.documents.push(make_corrupted_doc("bad2.go"));

        write_scip_index_full(&mut scip_file, index);

        let result = build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ));
        assert!(
            result.is_err(),
            "Should fail when >50% of documents are corrupted"
        );
        let err_msg = format!("{}", result.unwrap_err());
        assert!(
            err_msg.contains("2 of 3"),
            "Error message should report skip count: {err_msg}"
        );
    }

    /// At exactly 50% failure rate (1 of 2), the converter should still
    /// succeed — the threshold is strictly greater than 50%.
    #[test]
    fn test_error_isolation_succeeds_at_50_percent() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        // 1 valid, 1 corrupted → exactly 50%
        index.documents.push(make_valid_doc(
            "good.go",
            "scip-go gomod pkg 1.0 `pkg`/Half.",
        ));
        index.documents.push(make_corrupted_doc("bad.go"));

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("Should succeed at exactly 50% failure rate");
    }

    /// All documents valid — zero skips, no error, all facts emitted.
    #[test]
    fn test_error_isolation_no_errors() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");

        let mut index = Index::new();
        index
            .documents
            .push(make_valid_doc("a.go", "scip-go gomod pkg 1.0 `pkg`/Alpha."));
        index
            .documents
            .push(make_valid_doc("b.go", "scip-go gomod pkg 1.0 `pkg`/Beta."));

        write_scip_index_full(&mut scip_file, index);

        build_json(build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        ))
        .expect("Should succeed with no corrupted documents");

        let output = std::fs::read_to_string(output_json.path()).expect("unable to read output");

        let symbol_facts =
            find_predicate_facts(&output, "scip.Symbol.1").expect("scip.Symbol.1 not found");
        let symbols = symbol_facts.as_array().expect("facts should be array");
        assert_eq!(
            symbols.len(),
            2,
            "Both documents' symbols should be emitted"
        );
    }

    fn occurrence(symbol: &str, range: Vec<i32>, roles: &[ScipSymbolRole]) -> ScipOccurrence {
        let mut occ = ScipOccurrence::new();
        occ.symbol = symbol.to_string();
        occ.range = range;
        occ.symbol_roles = roles.iter().fold(0, |bits, role| bits | role.value());
        occ
    }

    /// A Rust test function's definition and a call to `parse` from its body:
    /// both are marked as test code, and the call also as a read.
    fn doc_with_test_roles() -> Document {
        let mut doc = Document::new();
        doc.relative_path = "src/tests.rs".to_string();
        doc.language = "rust".to_string();
        doc.occurrences.push(occurrence(
            "rust-analyzer cargo demo 0.1.0 tests/parses_empty().",
            vec![4, 7, 19],
            &[ScipSymbolRole::Definition, ScipSymbolRole::Test],
        ));
        doc.occurrences.push(occurrence(
            "rust-analyzer cargo demo 0.1.0 parse().",
            vec![5, 8, 13],
            &[ScipSymbolRole::ReadAccess, ScipSymbolRole::Test],
        ));
        doc
    }

    /// Converts `doc` with the default arguments and returns the JSON output.
    fn convert(doc: Document) -> String {
        convert_with(doc, false)
    }

    /// Converts `doc` with the default arguments, plus `--symbol-parts` if
    /// `symbol_parts`, and returns the JSON output.
    fn convert_with(doc: Document, symbol_parts: bool) -> String {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json = NamedTempFile::new().expect("unable to create temp file");
        write_scip_index(&mut scip_file, doc);

        let mut args = build_args(
            scip_file.path().to_path_buf(),
            output_json.path().to_path_buf(),
        );
        args.symbol_parts = symbol_parts;
        build_json(args).expect("failure building JSON");
        std::fs::read_to_string(output_json.path()).expect("unable to read output")
    }

    /// Sorted `(symbol, location)` ids of the `predicate` facts.
    fn occurrence_keys(json: &str, predicate: &str) -> Vec<(u64, u64)> {
        let Some(facts) = find_predicate_facts(json, predicate) else {
            return Vec::new();
        };
        let mut keys: Vec<_> = facts
            .as_array()
            .expect("facts should be array")
            .iter()
            .map(|fact| {
                let key = &fact["key"];
                (
                    key["symbol"].as_u64().expect("symbol should be an id"),
                    key["location"].as_u64().expect("location should be an id"),
                )
            })
            .collect();
        keys.sort_unstable();
        keys
    }

    /// Sorted `(symbol, location, role)` of the `predicate` role facts, whose
    /// occurrence is in `field`.
    fn role_facts(json: &str, predicate: &str, field: &str) -> Vec<(u64, u64, u64)> {
        let Some(facts) = find_predicate_facts(json, predicate) else {
            return Vec::new();
        };
        let mut roles: Vec<_> = facts
            .as_array()
            .expect("facts should be array")
            .iter()
            .map(|fact| {
                let occurrence = &fact["key"][field]["key"];
                (
                    occurrence["symbol"]
                        .as_u64()
                        .expect("symbol should be an id"),
                    occurrence["location"]
                        .as_u64()
                        .expect("location should be an id"),
                    fact["key"]["role"]
                        .as_u64()
                        .expect("role should be a number"),
                )
            })
            .collect();
        roles.sort_unstable();
        roles
    }

    fn fact_ids(json: &str, predicate: &str) -> HashSet<u64> {
        find_predicate_facts(json, predicate)
            .map(|facts| {
                facts
                    .as_array()
                    .expect("facts should be array")
                    .iter()
                    .map(|fact| fact["id"].as_u64().expect("fact should have an id"))
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Role facts are written for definitions and for references.
    #[test]
    fn test_symbol_roles_written_for_definitions_and_references() {
        let output = convert(doc_with_test_roles());

        let [(def_symbol, def_location)] = occurrence_keys(&output, "scip.Definition.1")[..] else {
            panic!("expected one definition");
        };
        assert_eq!(
            role_facts(&output, "scip.DefinitionRole.1", "defn"),
            vec![(def_symbol, def_location, SymbolRole::Test as u64)],
            "the definition's only role besides Definition is Test"
        );

        let [(ref_symbol, ref_location)] = occurrence_keys(&output, "scip.Reference.1")[..] else {
            panic!("expected one reference");
        };
        assert_eq!(
            role_facts(&output, "scip.ReferenceRole.1", "xref"),
            vec![
                (ref_symbol, ref_location, SymbolRole::ReadAccess as u64),
                (ref_symbol, ref_location, SymbolRole::Test as u64),
            ],
            "the reference has the ReadAccess and Test roles"
        );
    }

    #[test]
    fn test_symbol_roles_skip_definition_and_unnamed_bits() {
        let mut doc = Document::new();
        doc.relative_path = "lib.h".to_string();
        doc.language = "cpp".to_string();
        let mut declaration = occurrence(
            "cxx . . $ Widget#",
            vec![1, 6, 12],
            &[ScipSymbolRole::ForwardDefinition],
        );
        // A bit that scip.proto does not name.
        declaration.symbol_roles |= 0x100;
        doc.occurrences.push(declaration);
        doc.occurrences.push(occurrence(
            "cxx . . $ make().",
            vec![3, 4, 8],
            &[ScipSymbolRole::Definition],
        ));
        let output = convert(doc);

        let [(widget, declaration_location)] = occurrence_keys(&output, "scip.Reference.1")[..]
        else {
            panic!("a forward definition without Definition should be one reference");
        };
        assert_eq!(
            role_facts(&output, "scip.ReferenceRole.1", "xref"),
            vec![(
                widget,
                declaration_location,
                SymbolRole::ForwardDefinition as u64
            )],
            "only ForwardDefinition, not the unnamed bit"
        );
        assert_eq!(occurrence_keys(&output, "scip.Definition.1").len(), 1);
        assert!(
            role_facts(&output, "scip.DefinitionRole.1", "defn").is_empty(),
            "Definition alone should give no role fact"
        );
    }

    #[test]
    fn test_sharded_symbol_roles_carry_their_symbol_and_location() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json_dir = tempfile::TempDir::new().expect("unable to create temp dir");
        write_scip_index(&mut scip_file, doc_with_test_roles());

        let mut args = build_args(
            scip_file.path().to_path_buf(),
            output_json_dir.path().to_path_buf(),
        );
        args.shard = Some(1);
        build_json(args).expect("failure building JSON");

        let shards: Vec<String> = std::fs::read_dir(output_json_dir.path())
            .unwrap()
            .map(|entry| std::fs::read_to_string(entry.unwrap().path()).unwrap())
            .collect();
        let mut role_count = 0;
        for json in &shards {
            let symbols = fact_ids(json, "scip.Symbol.1");
            let locations = fact_ids(json, "scip.FileRange.1");
            let roles = role_facts(json, "scip.DefinitionRole.1", "defn")
                .into_iter()
                .chain(role_facts(json, "scip.ReferenceRole.1", "xref"));
            for (symbol, location, _) in roles {
                assert!(symbols.contains(&symbol), "symbol {symbol} not in shard");
                assert!(
                    locations.contains(&location),
                    "location {location} not in shard"
                );
                role_count += 1;
            }
        }
        assert_eq!(
            role_count, 3,
            "Test on the definition, ReadAccess and Test on the reference"
        );
    }

    /// The parts of a symbol as written in a `scip.ParsedSymbol` key: the
    /// scheme, the package's manager, name and version, then each descriptor
    /// as `(name, disambiguator, suffix)`, first descriptor first.
    type Parts = (String, [String; 3], Vec<(String, String, u64)>);

    /// The value of an inline string-keyed fact such as `{"key": "util"}`.
    fn key_str(fact: &serde_json::Value) -> String {
        fact["key"]
            .as_str()
            .expect("fact key should be a string")
            .to_string()
    }

    /// Reads a `scip.ParsedSymbol` key.
    fn parts_of_key(key: &serde_json::Value) -> Parts {
        let package = &key["packageInfo"]["key"];
        let mut descriptors = Vec::new();
        let mut chain = Some(&key["descriptors"]["key"]);
        while let Some(link) = chain {
            let descriptor = &link["descriptor"];
            descriptors.push((
                key_str(&descriptor["name"]),
                key_str(&descriptor["disambiguator"]),
                descriptor["suffix"]
                    .as_u64()
                    .expect("suffix should be a number"),
            ));
            chain = link.get("enclosing").map(|enclosing| &enclosing["key"]);
        }
        descriptors.reverse();
        (
            key_str(&key["scheme"]),
            [
                key_str(&package["manager"]),
                key_str(&package["name"]),
                key_str(&package["version"]),
            ],
            descriptors,
        )
    }

    /// The facts of `predicate` keyed by id.
    fn facts_by_id(json: &str, predicate: &str) -> HashMap<u64, serde_json::Value> {
        find_predicate_facts(json, predicate)
            .map(|facts| {
                facts
                    .as_array()
                    .expect("facts should be array")
                    .iter()
                    .map(|fact| {
                        (
                            fact["id"].as_u64().expect("fact should have an id"),
                            fact["key"].clone(),
                        )
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    /// The parts of each symbol, read through `predicate`
    /// (`scip.SymbolParts.1` or `scip.PartsSymbol.1`), keyed by symbol string.
    fn symbol_parts(json: &str, predicate: &str) -> HashMap<String, Parts> {
        let symbols = facts_by_id(json, "scip.Symbol.1");
        let parsed = facts_by_id(json, "scip.ParsedSymbol.1");
        let Some(facts) = find_predicate_facts(json, predicate) else {
            return HashMap::new();
        };
        facts
            .as_array()
            .expect("facts should be array")
            .iter()
            .map(|fact| {
                let symbol = &symbols[&fact["key"]["symbol"].as_u64().expect("symbol id")];
                let parts = &parsed[&fact["key"]["parts"].as_u64().expect("parts id")];
                (
                    symbol.as_str().expect("symbol string").to_string(),
                    parts_of_key(parts),
                )
            })
            .collect()
    }

    /// One reference to each symbol in `symbols`, in a Python document.
    fn doc_referencing(symbols: &[&str]) -> Document {
        let mut doc = Document::new();
        doc.relative_path = "mypkg/main.py".to_string();
        doc.language = "python".to_string();
        doc.occurrences = symbols
            .iter()
            .zip(1..)
            .map(|(symbol, line)| occurrence(symbol, vec![line, 0, 4], &[]))
            .collect();
        doc
    }

    fn descriptor(
        name: &str,
        disambiguator: &str,
        suffix: DescriptorSuffix,
    ) -> (String, String, u64) {
        (name.to_string(), disambiguator.to_string(), suffix as u64)
    }

    fn package(manager: &str, name: &str, version: &str) -> [String; 3] {
        [manager.to_string(), name.to_string(), version.to_string()]
    }

    #[test]
    fn test_symbol_parts_of_global_symbols() {
        use DescriptorSuffix::*;
        let method = "scip-python python mypkg 1.0 `util`/Reader#Inner#run(+1).";
        let parameter = "scip-python python mypkg 1.0 `util`/Reader#close().(path)";
        let type_parameter = "scip-python python mypkg 1.0 `util`/Box#[T]";
        let escaped = "scip-python python mypkg 1.0 `util`/`odd name``s`.";
        let macro_with_empty_package = "rust-analyzer . . . macros/println!";
        let output = convert_with(
            doc_referencing(&[
                method,
                parameter,
                type_parameter,
                escaped,
                macro_with_empty_package,
            ]),
            true,
        );
        let parts = symbol_parts(&output, "scip.SymbolParts.1");

        let python = || ("scip-python".to_string(), package("python", "mypkg", "1.0"));
        let util = descriptor("util", "", Namespace);
        let reader = descriptor("Reader", "", Type);
        let expected: HashMap<String, Parts> = [
            (
                method,
                python(),
                vec![
                    util.clone(),
                    reader.clone(),
                    descriptor("Inner", "", Type),
                    descriptor("run", "+1", Method),
                ],
            ),
            (
                parameter,
                python(),
                vec![
                    util.clone(),
                    reader,
                    descriptor("close", "", Method),
                    descriptor("path", "", Parameter),
                ],
            ),
            (
                type_parameter,
                python(),
                vec![
                    util.clone(),
                    descriptor("Box", "", Type),
                    descriptor("T", "", TypeParameter),
                ],
            ),
            (
                escaped,
                python(),
                vec![util, descriptor("odd name`s", "", Term)],
            ),
            (
                macro_with_empty_package,
                ("rust-analyzer".to_string(), package("", "", "")),
                vec![
                    descriptor("macros", "", Namespace),
                    descriptor("println", "", Macro),
                ],
            ),
        ]
        .into_iter()
        .map(|(symbol, (scheme, package), descriptors)| {
            (symbol.to_string(), (scheme, package, descriptors))
        })
        .collect();
        assert_eq!(parts, expected, "each global symbol should have its parts");

        assert_eq!(
            symbol_parts(&output, "scip.PartsSymbol.1"),
            parts,
            "scip.PartsSymbol should have the same pairs as scip.SymbolParts"
        );
    }

    /// A macro's descriptor name has no `!`, but its `scip.SymbolName` keeps it.
    #[test]
    fn test_macro_symbol_name_keeps_bang() {
        let output = convert_with(
            doc_referencing(&["rust-analyzer . . . macros/println!"]),
            true,
        );
        let names: Vec<String> = facts_by_id(&output, "scip.LocalName.1")
            .values()
            .map(|name| name.as_str().expect("name string").to_string())
            .collect();
        assert_eq!(
            names,
            vec!["println!".to_string()],
            "SymbolName should be println!"
        );
    }

    #[test]
    fn test_no_symbol_parts_for_local_or_malformed_symbols() {
        let output = convert_with(
            doc_referencing(&["local 0", "s:010ContactRowA10CacheTests"]),
            true,
        );
        assert_eq!(
            fact_ids(&output, "scip.Symbol.1").len(),
            2,
            "both symbols should still be written"
        );
        assert!(
            symbol_parts(&output, "scip.SymbolParts.1").is_empty(),
            "a local symbol and a symbol without descriptors have no parts"
        );
    }

    #[test]
    fn test_no_symbol_parts_by_default() {
        let output = convert(doc_referencing(&[
            "scip-python python mypkg 1.0 `util`/Reader#",
        ]));
        for predicate in [
            "scip.ParsedSymbol.1",
            "scip.SymbolParts.1",
            "scip.PartsSymbol.1",
        ] {
            assert!(
                find_predicate_facts(&output, predicate).is_none(),
                "{predicate} should not be written without --symbol-parts"
            );
        }
    }

    #[test]
    fn test_sharded_symbol_parts_carry_their_symbol_and_parts() {
        let mut scip_file = NamedTempFile::new().expect("unable to create temp file");
        let output_json_dir = tempfile::TempDir::new().expect("unable to create temp dir");
        write_scip_index(
            &mut scip_file,
            doc_referencing(&[
                "scip-python python mypkg 1.0 `util`/Reader#",
                "scip-python python mypkg 1.0 `util`/Reader#close().",
            ]),
        );

        let mut args = build_args(
            scip_file.path().to_path_buf(),
            output_json_dir.path().to_path_buf(),
        );
        args.shard = Some(1);
        args.symbol_parts = true;
        build_json(args).expect("failure building JSON");

        let shards: Vec<String> = std::fs::read_dir(output_json_dir.path())
            .unwrap()
            .map(|entry| std::fs::read_to_string(entry.unwrap().path()).unwrap())
            .collect();
        let symbols_with_parts: usize = shards
            .iter()
            .map(|json| symbol_parts(json, "scip.SymbolParts.1").len())
            .sum();
        assert_eq!(
            symbols_with_parts, 2,
            "each symbol's parts should be readable within its shard"
        );
    }
}
