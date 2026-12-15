//! Command line interface for the `cargo-anatomy` tool.
//!
//! The binary wraps the analysis routines provided by the library and exposes
//! them as a `cargo` subcommand. It can inspect an entire workspace and emit
//! human readable or JSON reports describing structural metrics.
mod diagram;
mod layout;
mod scatter;

use cargo_anatomy::{
    analyze_cargo_packages_for_diagram, cargo_dependency_graph, crate_target_name,
    AbstractionMeasure, AnalysisHost, CrateDetail, CrateKind,
};
use cargo_metadata::{DependencyKind, Metadata, MetadataCommand, NodeDep, Package, Resolve};
use clap::{Arg, ArgAction, Command, ValueEnum};
use log::info;
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};

#[derive(Clone, Copy)]
enum OutputFormat {
    Json,
    Yaml,
    Diagram(diagram::Format),
    Svg,
}

impl OutputFormat {
    fn parse(value: &str) -> Result<Self, String> {
        match value {
            "json" => Ok(Self::Json),
            "yaml" => Ok(Self::Yaml),
            "dot" => Ok(Self::Diagram(diagram::Format::Dot)),
            "mermaid" => Ok(Self::Diagram(diagram::Format::Mermaid)),
            "svg" => Ok(Self::Svg),
            _ => Err(format!(
                "unknown output format {value:?}, expected json, yaml, dot, mermaid or svg"
            )),
        }
    }
}

#[derive(Clone, Copy, ValueEnum)]
enum GraphKind {
    /// Coupling among types and free functions, with dependency edges when -a is set
    Types,
    /// Resolved direct normal Cargo dependencies for the host
    Cargo,
    /// Source dependencies weighted by the number of distinct source symbols
    Symbols,
}

fn finite_threshold(value: &str) -> Result<f64, String> {
    match value.parse::<f64>() {
        Ok(number) if number.is_finite() => Ok(number),
        _ => Err(format!("expected a finite number, got {value:?}")),
    }
}

fn read_config(path: &Path) -> Result<cargo_anatomy::Config, Box<dyn std::error::Error>> {
    let source = std::fs::read_to_string(path)
        .map_err(|error| format!("failed to read config {}: {error}", path.display()))?;
    let config = toml::from_str::<cargo_anatomy::Config>(&source)
        .map_err(|error| format!("failed to parse config {}: {error}", path.display()))?;
    let evaluation = &config.evaluation;
    for (setting, value) in [
        (
            "abstraction.abstract_min",
            evaluation.abstraction.abstract_min,
        ),
        (
            "abstraction.concrete_max",
            evaluation.abstraction.concrete_max,
        ),
        ("cohesion.high_gt", evaluation.cohesion.high_gt),
        (
            "instability.unstable_min",
            evaluation.instability.unstable_min,
        ),
        ("instability.stable_max", evaluation.instability.stable_max),
        ("distance.good_max", evaluation.distance.good_max),
        ("distance.bad_min", evaluation.distance.bad_min),
    ] {
        if !value.is_finite() {
            return Err(format!(
                "invalid config {}: evaluation.{setting} must be finite",
                path.display()
            )
            .into());
        }
    }
    Ok(config)
}

const METRICS_HELP: &[&str] = &[
    "Metrics:",
    "  N  - number of types and free functions",
    "  R  - number of internal relationships among types and free functions",
    "  H  - relational cohesion: (R + 1)/N",
    "  Ca - afferent coupling: external types or free functions that use a counted definition here",
    "  Ce - efferent coupling: types or free functions here that use a counted definition elsewhere",
    "  A  - abstraction: traits / N",
    "  I  - instability: Ce / (Ce + Ca)",
    "  D  - distance from main sequence: |A + I - 1| / sqrt(2)",
    "  D' - normalized distance: |A + I - 1|",
];

const EVALUATION_HELP: &[&str] = &[
    "Evaluation:",
    "  A  - >=0.7 abstract, <=0.3 concrete, otherwise mixed",
    "  H  - >1.0 high, otherwise low",
    "  I  - >=0.7 unstable, <=0.3 stable, otherwise moderate",
    "  D' - <=0.4 good; >=0.6 useless if A+I-1 >= 0 else painful; otherwise balanced",
];

const EXTERNAL_SCOPE_HELP: &[&str] = &[
    "Selectors for direct external dependencies of workspace members:",
    "  pkg:<NAME>          package name exact match (Cargo.toml package.name)",
    "  pkg-prefix:<PREFIX> package name prefix match",
    "  crate:<NAME>        Rust crate name exact match (code-side name)",
    "  crate-prefix:<PFX>  Rust crate name prefix match",
    "  dep:<KEY>           dependency key match ([dependencies] entry key)",
    "  Notes: requires -x/--include-external, repeatable and comma-separated",
];

const CONFIG_TEMPLATE: &str = "# Configuration for cargo-anatomy\n\n\
[evaluation]\n\
  [evaluation.abstraction]\n\
  # Minimum ratio considered abstract\n\
  abstract_min = 0.7\n\
  # Maximum ratio considered concrete\n\
  concrete_max = 0.3\n\
  # What stands for abstraction in D, D', the evaluations, the threshold\n\
  # checks, the diagram labels and the scatter:\n\
  #   \"a\"            what a package offers: traits / N\n\
  #   \"a_effective\"  what its dependents use: incoming dependencies on traits / all incoming\n\
  measure = \"a\"\n\
\n\
  [evaluation.cohesion]\n\
  # Values greater than this are high cohesion\n\
  high_gt = 1.0\n\
\n\
  [evaluation.instability]\n\
  # Minimum ratio considered unstable\n\
  unstable_min = 0.7\n\
  # Maximum ratio considered stable\n\
  stable_max = 0.3\n\
\n\
  [evaluation.distance]\n\
  # Maximum normalized distance considered good\n\
  good_max = 0.4\n\
  # Minimum normalized distance considered bad\n\
  bad_min = 0.6\n";

/// Write a default configuration file to the given path.
///
/// If the file already exists it will not be overwritten.
fn init_config<P: AsRef<Path>>(path: P) -> Result<(), Box<dyn std::error::Error>> {
    use std::io::Write;

    let p = path.as_ref();
    let mut file = match std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(p)
    {
        Ok(file) => file,
        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {
            eprintln!("{} already exists", p.display());
            return Ok(());
        }
        Err(error) => return Err(error.into()),
    };
    file.write_all(CONFIG_TEMPLATE.as_bytes())?;
    println!("created {}", p.display());
    Ok(())
}

#[derive(Clone, Debug)]
enum ExternalScope {
    Package(String),
    PackagePrefix(String),
    Crate(String),
    CratePrefix(String),
    Dependency(String),
}

impl ExternalScope {
    fn parse(raw: &str) -> Result<Self, String> {
        let (kind, value) = raw
            .split_once(':')
            .ok_or_else(|| format!("invalid scope `{raw}`: expected KIND:VALUE"))?;
        if value.is_empty() {
            return Err(format!("invalid scope `{raw}`: VALUE must not be empty"));
        }
        match kind {
            "pkg" => Ok(Self::Package(value.to_string())),
            "pkg-prefix" => Ok(Self::PackagePrefix(value.to_string())),
            "crate" => Ok(Self::Crate(value.to_string())),
            "crate-prefix" => Ok(Self::CratePrefix(value.to_string())),
            "dep" => Ok(Self::Dependency(value.to_string())),
            _ => Err(format!(
                "invalid scope `{raw}`: KIND must be one of pkg, pkg-prefix, crate, crate-prefix, dep"
            )),
        }
    }

    fn matches(&self, source: &Package, dep: &NodeDep, target: &Package) -> bool {
        match self {
            Self::Package(name) => target.name.as_str() == name,
            Self::PackagePrefix(prefix) => target.name.as_str().starts_with(prefix),
            Self::Crate(name) => crate_target_name(target) == *name,
            Self::CratePrefix(prefix) => crate_target_name(target).starts_with(prefix),
            Self::Dependency(key) => source.dependencies.iter().any(|declared| {
                declared.kind == DependencyKind::Normal
                    && declared.rename.as_deref().unwrap_or(&declared.name) == key
                    && declared.name == target.name.as_str()
                    && declared.req.matches(&target.version)
                    && declared.rename.as_ref().map_or_else(
                        || crate_target_name(target) == dep.name,
                        |alias| alias.replace('-', "_") == dep.name,
                    )
            }),
        }
    }
}

/// Additional details emitted with `-a`.
#[derive(Clone, Serialize)]
struct CrateDetails {
    /// Classification of the crate as workspace or external.
    kind: cargo_anatomy::CrateKind,
    /// Types, free functions and macros defined within the crate.
    classes: Vec<cargo_anatomy::ClassInfo>,
    /// Internal dependency map.
    internal_depends_on: BTreeMap<String, Vec<String>>,
    /// Inverse of `internal_depends_on`.
    internal_depended_by: BTreeMap<String, Vec<String>>,
    /// External dependencies keyed by source symbol and destination crate.
    external_depends_on: BTreeMap<String, BTreeMap<String, Vec<String>>>,
    /// External dependents keyed by target symbol and source crate.
    external_depended_by: BTreeMap<String, BTreeMap<String, Vec<String>>>,
}

/// Top-level entry for each crate in the output.
#[derive(Clone, Serialize)]
struct OutputEntry {
    /// Crate name as used by `cargo`.
    crate_name: String,
    /// Raw metrics.
    metrics: cargo_anatomy::Metrics,
    /// Evaluation of the metrics.
    evaluation: cargo_anatomy::Evaluation,
    /// Optional detailed information.
    #[serde(skip_serializing_if = "Option::is_none")]
    details: Option<CrateDetails>,
}

/// Non-fatal issues encountered during analysis.
#[derive(Serialize)]
struct Warnings {
    /// Cycles detected in the crate dependency graph.
    dependency_cycles: Vec<Vec<String>>,
}

/// Information about the running tool included in the output.
#[derive(Serialize, Clone)]
struct ToolInfo {
    /// Version of the `cargo-anatomy` binary.
    version: &'static str,
    /// Platform used for analysis, as OS/architecture.
    target: String,
}

/// Metadata embedded at the root of the output.
#[derive(Serialize, Clone)]
struct Meta {
    /// Details about the `cargo-anatomy` tool.
    #[serde(rename = "cargo-anatomy")]
    cargo_anatomy: ToolInfo,
    /// Configuration used for the analysis.
    config: cargo_anatomy::Config,
}

/// Root object emitted for any serialised output format.
#[derive(Serialize)]
struct OutputRoot {
    /// Metadata about the run.
    meta: Meta,
    /// Per-crate analysis results.
    crates: Vec<OutputEntry>,
    /// Instability against abstraction for every crate, as `-o svg` draws it.
    scatter: scatter::Scatter,
    /// Additional warnings.
    warnings: Warnings,
}

/// One package as the scatter places it, with abstraction measured as `y` says.
/// The analysis worked out the distance and its evaluation with the same measure.
fn scatter_sample<'a>(
    name: &'a str,
    detail: &CrateDetail,
    y: AbstractionMeasure,
) -> scatter::Sample<'a> {
    scatter::Sample {
        name,
        x: detail.metrics.i,
        y: detail.metrics.abstraction(y),
        evaluation: detail.evaluation.d_prime.clone(),
        kind: detail.kind,
    }
}

fn emit_results(
    mut details: HashMap<String, CrateDetail>,
    name_map: &[(String, String)],
    cycles: Vec<Vec<String>>,
    format: OutputFormat,
    include_details: bool,
    diagram_options: &diagram::Options<'_>,
    meta: Meta,
) -> Result<(), Box<dyn std::error::Error>> {
    let measure = meta.config.evaluation.abstraction.measure;
    let scatter = scatter::build(
        measure,
        name_map.iter().map(|(crate_name, package_name)| {
            scatter_sample(package_name, &details[crate_name], measure)
        }),
    );
    let crates = name_map
        .iter()
        .map(|(crate_name, package_name)| {
            let detail = details
                .remove(crate_name)
                .expect("every package has analysis results");
            OutputEntry {
                crate_name: package_name.clone(),
                metrics: detail.metrics,
                evaluation: detail.evaluation,
                details: include_details.then_some(CrateDetails {
                    kind: detail.kind,
                    classes: detail.classes,
                    internal_depends_on: detail.internal_depends_on,
                    internal_depended_by: detail.internal_depended_by,
                    external_depends_on: detail.external_depends_on,
                    external_depended_by: detail.external_depended_by,
                }),
            }
        })
        .collect();
    let root = OutputRoot {
        meta,
        crates,
        scatter,
        warnings: Warnings {
            dependency_cycles: cycles,
        },
    };
    let out_str = match format {
        OutputFormat::Json => cargo_anatomy::loc_try!(serde_json::to_string(&root)),
        OutputFormat::Yaml => cargo_anatomy::loc_try!(serde_norway::to_string(&root)),
        OutputFormat::Diagram(format) => {
            diagram::render(&root.crates, name_map, diagram_options, format)
        }
        OutputFormat::Svg => scatter::svg(&root.scatter),
    };
    println!("{}", out_str);
    Ok(())
}

fn select_packages<'a>(
    metadata: &'a Metadata,
    include_external: bool,
    scopes: &[ExternalScope],
    host: &AnalysisHost,
) -> Result<Vec<&'a Package>, Box<dyn std::error::Error>> {
    let workspace: HashSet<_> = metadata.workspace_members.iter().collect();
    if !include_external {
        return Ok(metadata
            .packages
            .iter()
            .filter(|pkg| workspace.contains(&pkg.id))
            .collect());
    }
    let resolve = resolved_graph(metadata)?;
    let packages: HashMap<_, _> = metadata.packages.iter().map(|pkg| (&pkg.id, pkg)).collect();
    let mut external = HashSet::new();
    for node in resolve
        .nodes
        .iter()
        .filter(|node| workspace.contains(&node.id))
    {
        let source = packages[&node.id];
        for dep in node
            .deps
            .iter()
            .filter(|dep| !workspace.contains(&dep.pkg) && host.includes_normal_dependency(dep))
        {
            let target = packages[&dep.pkg];
            if scopes.is_empty()
                || scopes
                    .iter()
                    .any(|scope| scope.matches(source, dep, target))
            {
                external.insert(&dep.pkg);
            }
        }
    }
    if !scopes.is_empty() && external.is_empty() {
        return Err("no external crates matched --external-scope".into());
    }
    Ok(metadata
        .packages
        .iter()
        .filter(|pkg| workspace.contains(&pkg.id) || external.contains(&pkg.id))
        .collect())
}

fn resolved_graph(metadata: &Metadata) -> Result<&Resolve, Box<dyn std::error::Error>> {
    metadata.resolve.as_ref().ok_or_else(|| {
        cargo_anatomy::error_with_location("missing resolved dependency graph from Cargo")
    })
}

fn read_metadata(
    manifest_path: Option<&Path>,
    resolve_dependencies: bool,
) -> Result<Metadata, Box<dyn std::error::Error>> {
    let mut cmd = MetadataCommand::new();
    if let Some(path) = manifest_path {
        cmd.manifest_path(path);
    }
    if !resolve_dependencies {
        cmd.no_deps();
    }
    cmd.exec().map_err(|error| {
        let message = error.to_string();
        if message.contains("failed to find a workspace root") {
            return cargo_anatomy::error_with_location(format!(
                "{message}\nhelp: crates that use `workspace = true` dependencies must be analyzed within their workspace or have those dependencies rewritten with explicit versions"
            ));
        }
        cargo_anatomy::error_with_location(error)
    })
}

/// Entry point for the `cargo-anatomy` CLI.
fn main() -> Result<(), Box<dyn std::error::Error>> {
    env_logger::Builder::from_default_env()
        .format_source_path(true)
        .format_line_number(true)
        .init();

    // When invoked as a cargo subcommand ("cargo anatomy"), cargo passes
    // "anatomy" as the first argument to this binary. Strip that token so
    // clap only sees the actual options provided by the user.
    let mut args: Vec<std::ffi::OsString> = std::env::args_os().collect();
    if args.get(1).map(|a| a == "anatomy").unwrap_or(false) {
        args.remove(1);
    }

    let matches = Command::new("cargo-anatomy")
        .version(env!("CARGO_PKG_VERSION"))
        .disable_help_flag(true)
        .after_help(format!(
            "{}\n\n{}\n\n{}",
            EXTERNAL_SCOPE_HELP.join("\n"),
            METRICS_HELP.join("\n"),
            EVALUATION_HELP.join("\n")
        ))
        .subcommand(
            Command::new("init")
                .about("Generate a template evaluation config")
                .arg(
                    Arg::new("path")
                        .value_name("PATH")
                        .help("Where to create the config file")
                        .required(false),
                ),
        )
        .arg(
            Arg::new("manifest-path")
                .long("manifest-path")
                .value_name("PATH")
                .value_parser(clap::value_parser!(PathBuf))
                .help("Path to Cargo.toml to analyze"),
        )
        .arg(
            Arg::new("all")
                .short('a')
                .long("all")
                .help("Show classes and dependency graphs")
                .action(ArgAction::SetTrue),
        )
        .arg(
            Arg::new("include-external")
                .short('x')
                .long("include-external")
                .help("Analyze direct external dependencies of workspace members. Use --external-scope to filter them")
                .action(ArgAction::SetTrue),
        )
        .arg(
            Arg::new("external-scope")
                .long("external-scope")
                .help("Filter -x external crates by scope selectors (see below)")
                .value_name("SCOPE")
                .value_delimiter(',')
                .action(ArgAction::Append),
        )
        .arg(
            Arg::new("show-types-crates")
                .long("show-types-crates")
                .help("Comma-separated list of crates to expand into symbols grouped by module")
                .value_name("CRATES")
                .value_delimiter(',')
                .action(ArgAction::Append),
        )
        .arg(
            Arg::new("show-types-crates-all")
                .long("show-types-crates-all")
                .help("Expand all workspace crates into symbols grouped by module (experimental)")
                .action(ArgAction::SetTrue),
        )
        .arg(
            Arg::new("focus")
                .long("focus")
                .help("Comma-separated list of crates to centre a DOT or Mermaid diagram on. Draws only these crates, their direct neighbours in the selected --graph view and the edges that touch them")
                .value_name("CRATES")
                .value_delimiter(',')
                .action(ArgAction::Append),
        )
        .arg(
            Arg::new("output")
                .short('o')
                .long("output")
                .help("Output format: json, yaml, dot, mermaid or svg. svg draws the scatter of instability against abstraction")
                .value_name("FORMAT")
                .value_parser(OutputFormat::parse)
                .default_value("json"),
        )
        .arg(
            Arg::new("graph")
                .long("graph")
                .help("Dependency view for DOT and Mermaid diagrams")
                .value_parser(clap::value_parser!(GraphKind))
                .default_value("types"),
        )
        .arg(
            Arg::new("abstraction")
                .long("abstraction")
                .help("What stands for abstraction in D, D', the evaluations, the threshold checks, the diagram labels and the scatter. Overrides evaluation.abstraction.measure of the config [default: a]")
                .value_name("MEASURE")
                .value_parser(clap::builder::PossibleValuesParser::new([
                    clap::builder::PossibleValue::new("a")
                        .help("Abstraction a package offers: traits / N"),
                    clap::builder::PossibleValue::new("a_effective").aliases(["a-effective", "a_used", "a-used"]).help(
                        "Effective abstraction, abstraction as dependents use it: incoming dependencies on traits / all incoming",
                    ),
                ])),
        )
        .arg(
            Arg::new("config")
                .short('c')
                .long("config")
                .help("Path to evaluation config file")
                .value_name("FILE")
                .value_parser(clap::value_parser!(PathBuf)),
        )
        .arg(
            Arg::new("h-lt")
                .long("h-lt")
                .allow_negative_numbers(true)
                .value_name("VAL")
                .value_parser(finite_threshold)
                .help("Fail if H < VAL (experimental)"),
        )
        .arg(
            Arg::new("h-le")
                .long("h-le")
                .allow_negative_numbers(true)
                .value_name("VAL")
                .value_parser(finite_threshold)
                .help("Fail if H <= VAL (experimental)"),
        )
        .arg(
            Arg::new("d-prime-gt")
                .long("d-prime-gt")
                .allow_negative_numbers(true)
                .value_name("VAL")
                .value_parser(finite_threshold)
                .help("Fail if D' > VAL (experimental)"),
        )
        .arg(
            Arg::new("d-prime-ge")
                .long("d-prime-ge")
                .allow_negative_numbers(true)
                .value_name("VAL")
                .value_parser(finite_threshold)
                .help("Fail if D' >= VAL (experimental)"),
        )
        .arg(
            Arg::new("help")
                .short('h')
                .action(ArgAction::Help)
                .long("help")
                .visible_short_alias('?')
                .help("Show this help message"),
        )
        .get_matches_from(args);

    if let Some(("init", sub_m)) = matches.subcommand() {
        let path = sub_m
            .get_one::<PathBuf>("path")
            .cloned()
            .unwrap_or_else(|| PathBuf::from(".anatomy.toml"));
        return init_config(path);
    }

    let include_external = matches.get_flag("include-external");
    let raw_external_scopes: Vec<String> = matches
        .get_many::<String>("external-scope")
        .into_iter()
        .flatten()
        .map(|s| s.to_string())
        .collect();
    let external_scopes = raw_external_scopes
        .iter()
        .map(|s| ExternalScope::parse(s))
        .collect::<Result<Vec<_>, _>>()
        .map_err(cargo_anatomy::error_with_location)?;
    if !include_external && !external_scopes.is_empty() {
        return Err(cargo_anatomy::error_with_location(
            "--external-scope requires -x/--include-external",
        ));
    }
    let show_all = matches.get_flag("all");
    let manifest_path = matches
        .get_one::<PathBuf>("manifest-path")
        .map(PathBuf::as_path);
    let show_types_crates_all = matches.get_flag("show-types-crates-all");
    let raw_show_types_crates: std::collections::HashSet<String> = matches
        .get_many::<String>("show-types-crates")
        .into_iter()
        .flatten()
        .map(|s| s.to_string())
        .collect();
    let format = *matches.get_one::<OutputFormat>("output").unwrap();
    let graph_kind = *matches.get_one::<GraphKind>("graph").unwrap();
    if !matches!(graph_kind, GraphKind::Types) && !matches!(format, OutputFormat::Diagram(_)) {
        return Err(cargo_anatomy::error_with_location(
            "--graph cargo and --graph symbols require -o dot or -o mermaid",
        ));
    }
    if matches!(graph_kind, GraphKind::Cargo)
        && (show_types_crates_all || !raw_show_types_crates.is_empty())
    {
        return Err(cargo_anatomy::error_with_location(
            "--graph cargo displays packages only and cannot be used with --show-types-crates or --show-types-crates-all",
        ));
    }
    let raw_focus: BTreeSet<String> = matches
        .get_many::<String>("focus")
        .into_iter()
        .flatten()
        .map(|s| s.to_string())
        .collect();
    if !raw_focus.is_empty() {
        if !matches!(format, OutputFormat::Diagram(_)) {
            return Err(cargo_anatomy::error_with_location(
                "--focus requires -o dot or -o mermaid",
            ));
        }
        if matches!(graph_kind, GraphKind::Types) && !show_all {
            return Err(cargo_anatomy::error_with_location(
                "--focus with --graph types requires -a/--all, which provides the edges that select the neighbours",
            ));
        }
    }
    let h_lt = matches.get_one::<f64>("h-lt").copied();
    let h_le = matches.get_one::<f64>("h-le").copied();
    let d_prime_gt = matches.get_one::<f64>("d-prime-gt").copied();
    let d_prime_ge = matches.get_one::<f64>("d-prime-ge").copied();

    let metadata = read_metadata(manifest_path, include_external)?;
    let mut config_used = if let Some(path) = matches.get_one::<PathBuf>("config") {
        read_config(path)?
    } else {
        let default = Path::new(&metadata.workspace_root).join(".anatomy.toml");
        if default.try_exists()? {
            read_config(&default)?
        } else {
            cargo_anatomy::Config::default()
        }
    };
    // The command line wins over the config, and the output reports what was used.
    match matches.get_one::<String>("abstraction").map(String::as_str) {
        Some("a") => config_used.evaluation.abstraction.measure = AbstractionMeasure::A,
        Some(_) => config_used.evaluation.abstraction.measure = AbstractionMeasure::AEffective,
        None => {}
    }
    let eval_thresholds = &config_used.evaluation;
    info!(
        "found {} workspace members",
        metadata.workspace_members.len()
    );

    let host = AnalysisHost::detect();
    let packages = select_packages(&metadata, include_external, &external_scopes, &host)?;
    let cargo_dependencies;
    let graph = match graph_kind {
        GraphKind::Types => diagram::Graph::Types,
        GraphKind::Symbols => diagram::Graph::Symbols,
        GraphKind::Cargo => {
            // Keep the same source analysis as the other views. Workspace-only
            // source analysis uses --no-deps, which omits resolved Cargo edges.
            let resolved;
            let graph_metadata = if include_external {
                &metadata
            } else {
                resolved = read_metadata(manifest_path, true)?;
                &resolved
            };
            cargo_dependencies =
                cargo_dependency_graph(resolved_graph(graph_metadata)?, &packages, &host);
            diagram::Graph::Cargo(&cargo_dependencies)
        }
    };
    let include_details = show_all || !matches!(graph, diagram::Graph::Types);
    let expand_symbols = include_details
        && matches!(format, OutputFormat::Diagram(_))
        && (show_types_crates_all || !raw_show_types_crates.is_empty());
    let results = analyze_cargo_packages_for_diagram(
        &metadata,
        &packages,
        eval_thresholds,
        &host,
        expand_symbols,
    )?;
    let mut expanded = HashSet::new();
    let mut diagrams = HashMap::new();
    let mut focus = HashSet::new();
    let mut unknown_focus = raw_focus.clone();
    let mut name_map = Vec::new();
    let mut details_map = HashMap::new();
    for (result, diagram) in results {
        if expand_symbols
            && ((show_types_crates_all && result.detail.kind == CrateKind::Workspace)
                || [&result.crate_name, &result.package_name, &result.graph_name]
                    .into_iter()
                    .any(|name| raw_show_types_crates.contains(name)))
        {
            expanded.insert(result.graph_name.clone());
        }
        let mut focused = false;
        for name in [&result.crate_name, &result.package_name, &result.graph_name] {
            focused |= raw_focus.contains(name);
            unknown_focus.remove(name);
        }
        if focused {
            focus.insert(result.graph_name.clone());
        }
        if expand_symbols {
            diagrams.insert(result.graph_name.clone(), diagram);
        }
        name_map.push((result.graph_name.clone(), result.package_name));
        details_map.insert(result.graph_name, result.detail);
    }
    if !unknown_focus.is_empty() {
        return Err(cargo_anatomy::error_with_location(format!(
            "--focus names crates that are not analyzed: {}",
            unknown_focus.into_iter().collect::<Vec<_>>().join(", ")
        )));
    }
    let cycles = cargo_anatomy::dependency_cycles(&details_map);

    let threshold_failed = details_map.values().any(|detail| {
        let metrics = &detail.metrics;
        h_lt.is_some_and(|limit| metrics.h < limit)
            || h_le.is_some_and(|limit| metrics.h <= limit)
            || d_prime_gt.is_some_and(|limit| metrics.d_prime > limit)
            || d_prime_ge.is_some_and(|limit| metrics.d_prime >= limit)
    });

    // Without a detected compiler host, analysis falls back to the platform this
    // binary was built for, so report that platform.
    let build_platform = format!("{}/{}", std::env::consts::OS, std::env::consts::ARCH);
    emit_results(
        details_map,
        &name_map,
        cycles,
        format,
        include_details,
        &diagram::Options {
            graph,
            expanded: &expanded,
            diagrams: &diagrams,
            focus: &focus,
            external_scopes: include_external.then_some(&raw_external_scopes),
            host: host.triple().unwrap_or(&build_platform),
            abstraction: config_used.evaluation.abstraction.measure,
        },
        Meta {
            cargo_anatomy: ToolInfo {
                version: env!("CARGO_PKG_VERSION"),
                target: host.platform().unwrap_or_else(|| build_platform.clone()),
            },
            config: config_used,
        },
    )?;
    if threshold_failed {
        std::process::exit(1);
    }
    Ok(())
}
