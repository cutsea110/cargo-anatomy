//! Utilities for analyzing Rust crates and computing package metrics.
//!
//! The library parses Rust source files and builds a dependency graph of the
//! types that appear within a crate. From this graph a number of classic
//! software metrics are derived, such as efferent/afferent coupling and
//! relational cohesion. These building blocks are used by the accompanying
//! `cargo-anatomy` binary, but the functions are generic enough to be consumed
//! by other tools as well.
mod analysis;
mod source;
mod workspace;

use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::io;
use std::panic::Location;
use syn::File;

pub use source::{parse_package, Host as AnalysisHost};
pub use workspace::{
    analyze_cargo_packages, analyze_cargo_packages_for_host, cargo_dependency_graph,
    crate_target_name, PackageAnalysis,
};
#[doc(hidden)]
pub use workspace::{
    analyze_cargo_packages_for_diagram, analyze_cargo_packages_for_host_with_modules,
};

/// Definition paths keyed by symbol name. Single-target crate roots are omitted.
/// In multi-target packages, paths begin with the defining target's label.
#[doc(hidden)]
pub type SymbolModules = BTreeMap<String, Vec<String>>;

/// Source information used to render expanded dependency diagrams.
#[doc(hidden)]
#[derive(Clone, Default)]
pub struct DiagramDetails {
    pub modules: SymbolModules,
    pub trait_implementations: BTreeMap<String, Vec<TraitImplementation>>,
}

#[doc(hidden)]
#[derive(Clone)]
pub struct TraitImplementation {
    pub package: String,
    pub symbol: String,
    pub also_referenced: bool,
}

/// Wrap an error with file and line information.
///
/// This helper is mainly used by the [`loc_try!`] macro so that any propagated
/// error retains its originating call site, which simplifies debugging.
///
/// # Examples
///
/// ```
/// use cargo_anatomy::error_with_location;
///
/// fn might_fail() -> Result<(), Box<dyn std::error::Error>> {
///     Err(error_with_location("boom"))
/// }
/// ```
#[track_caller]
pub fn error_with_location<E>(err: E) -> Box<dyn std::error::Error>
where
    E: std::fmt::Display,
{
    let loc = Location::caller();
    Box::new(io::Error::other(format!(
        "{} at {}:{}",
        err,
        loc.file(),
        loc.line()
    )))
}

/// Try expression and attach location info on error.
///
/// This macro behaves similarly to the `?` operator but ensures that any error
/// returned is first wrapped with [`error_with_location`]. It is primarily
/// intended for internal use.
#[macro_export]
macro_rules! loc_try {
    ($expr:expr) => {
        match $expr {
            Ok(val) => val,
            Err(err) => {
                return Err($crate::error_with_location(err));
            }
        }
    };
}

fn has_test_attr(attrs: &[syn::Attribute]) -> bool {
    !source::Cfg::default().active(attrs)
}

/// Represents the kind of item defined within a crate.
///
/// The variants correspond to common Rust constructs that can participate in
/// dependency relationships.
#[derive(Debug, Serialize, Clone, Copy)]
pub enum ClassKind {
    /// A `struct` definition.
    Struct,
    /// An `enum` definition.
    Enum,
    /// A `trait` definition.
    Trait,
    /// A `type` alias.
    TypeAlias,
    /// A free function definition.
    Function,
    /// A `macro_rules!` or other macro definition.
    Macro,
}

/// Metadata about a type, free function or macro defined in a crate.
#[derive(Debug, Serialize, Clone)]
pub struct ClassInfo {
    /// Source name, qualified when needed to distinguish definitions.
    pub name: String,
    /// Kind of the item.
    pub kind: ClassKind,
}

/// Specifies whether a crate belongs to the current workspace or is an
/// external dependency.
#[derive(Debug, Serialize, Clone, Copy, PartialEq, Eq)]
pub enum CrateKind {
    /// The crate lives in the workspace being analysed.
    Workspace,
    /// The crate is an external dependency.
    External,
}

/// Quantitative metrics describing the coupling and cohesion of a crate.
///
/// Values are derived from relationships between types and free functions and follow the
/// definitions popularised by Robert C. Martin. Each field is documented with
/// the formula used to compute it.
#[derive(Debug, Serialize, Clone)]
pub struct Metrics {
    /// Number of internal relationships among types and free functions.
    pub r: usize,
    /// Total number of type and free function definitions.
    pub n: usize,
    /// Relational cohesion calculated as `(r + 1) / n`.
    pub h: f64,
    /// Number of external types and free functions that depend on a counted definition here.
    pub ca: usize,
    /// Number of types and free functions here that depend on a counted definition elsewhere.
    pub ce: usize,
    /// Ratio of traits to all counted definitions.
    pub a: f64,
    /// Effective abstraction, abstraction as dependents use it: the share of incoming dependencies, each a
    /// pair of an external definition and the definition here it depends on, whose
    /// target is a trait. Equals `a` when nothing depends on the crate.
    pub a_effective: f64,
    /// Instability ratio `ce / (ce + ca)`.
    pub i: f64,
    /// Distance from the main sequence, with abstraction measured as the
    /// evaluation settings say ([`AbstractionThresholds::measure`]).
    pub d: f64,
    /// Normalised distance from the main sequence, with the same measure.
    pub d_prime: f64,
}

/// What stands for abstraction in the distance from the main sequence and in
/// everything that follows from it: `d`, `d_prime`, the evaluations, the
/// threshold checks, the diagram labels and the scatter.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, Deserialize, Serialize)]
pub enum AbstractionMeasure {
    /// Abstraction a package offers: traits / N ([`Metrics::a`]).
    #[default]
    #[serde(rename = "a")]
    A,
    /// Effective abstraction, abstraction as dependents use it: incoming
    /// dependencies on traits / all incoming ([`Metrics::a_effective`]).
    /// The former name `a_used` is still read.
    #[serde(rename = "a_effective", alias = "a_used")]
    AEffective,
}

/// Incoming dependencies of a crate, counted as pairs of an external definition
/// and the definition it depends on.
#[derive(Debug, Default, Clone, Copy)]
pub(crate) struct IncomingCounts {
    /// All such pairs.
    pub(crate) all: usize,
    /// The pairs whose target is a trait.
    pub(crate) on_traits: usize,
}

impl Metrics {
    /// The abstraction of the crate as `measure` takes it.
    pub fn abstraction(&self, measure: AbstractionMeasure) -> f64 {
        match measure {
            AbstractionMeasure::A => self.a,
            AbstractionMeasure::AEffective => self.a_effective,
        }
    }

    fn from_counts(
        n: usize,
        r: usize,
        ca: usize,
        ce: usize,
        traits: usize,
        incoming: IncomingCounts,
        measure: AbstractionMeasure,
    ) -> Self {
        let (h, a) = if n == 0 {
            (0.0, 0.0)
        } else {
            ((r as f64 + 1.0) / n as f64, traits as f64 / n as f64)
        };
        let i = if ca + ce == 0 {
            0.0
        } else {
            ce as f64 / (ca + ce) as f64
        };
        let a_effective = if incoming.all == 0 {
            a
        } else {
            incoming.on_traits as f64 / incoming.all as f64
        };
        let d_prime = match measure {
            AbstractionMeasure::A => (a + i - 1.0).abs(),
            AbstractionMeasure::AEffective => (a_effective + i - 1.0).abs(),
        };
        Self {
            n,
            r,
            h,
            ca,
            ce,
            a,
            a_effective,
            i,
            d: d_prime / 2f64.sqrt(),
            d_prime,
        }
    }
}

/// Qualitative evaluation of a crate's level of abstraction.
#[derive(Debug, Serialize, Clone)]
#[serde(rename_all = "lowercase")]
pub enum AbstractionEval {
    /// More than the configured fraction of items are traits.
    Abstract,
    /// A mix of concrete and abstract items.
    Mixed,
    /// Dominated by concrete types.
    Concrete,
}

/// Qualitative evaluation of relational cohesion.
#[derive(Debug, Serialize, Clone)]
#[serde(rename_all = "lowercase")]
pub enum CohesionEval {
    /// Cohesion exceeds the configured high threshold.
    High,
    /// Cohesion does not exceed the high threshold.
    Low,
}

/// Qualitative evaluation of stability based on dependency ratios.
#[derive(Debug, Serialize, Clone)]
#[serde(rename_all = "lowercase")]
pub enum StabilityEval {
    /// Few outgoing dependencies, considered stable.
    Stable,
    /// Balance of incoming and outgoing dependencies.
    Moderate,
    /// Many outgoing dependencies, considered unstable.
    Unstable,
}

/// Qualitative evaluation of the normalised distance from the main sequence.
#[derive(Debug, Serialize, Clone)]
#[serde(rename_all = "lowercase")]
pub enum DistanceEval {
    /// Falls within the good range near the main sequence.
    Good,
    /// Neither particularly good nor problematic.
    Balanced,
    /// Far from the main sequence on the stable side.
    Painful,
    /// Far from the main sequence on the unstable side.
    Useless,
}

/// Human readable evaluation for a set of metrics.
#[derive(Debug, Serialize, Clone)]
pub struct Evaluation {
    /// Result of evaluating abstraction.
    pub a: AbstractionEval,
    /// Result of evaluating cohesion.
    pub h: CohesionEval,
    /// Result of evaluating instability.
    pub i: StabilityEval,
    /// Result of evaluating distance from the main sequence.
    pub d_prime: DistanceEval,
}

/// Metrics accompanied by their qualitative evaluation, used for output.
#[derive(Debug, Serialize, Clone)]
pub struct MetricsResult {
    /// Raw quantitative metrics.
    pub metrics: Metrics,
    /// Human readable evaluation of those metrics.
    pub evaluation: Evaluation,
}

/// Groups together threshold values used when evaluating metrics.
#[derive(Debug, Clone, Deserialize, Serialize, Default)]
#[serde(deny_unknown_fields)]
pub struct EvaluationThresholds {
    /// Thresholds governing abstraction classification.
    #[serde(default)]
    pub abstraction: AbstractionThresholds,
    /// Thresholds for relational cohesion.
    #[serde(default)]
    pub cohesion: CohesionThresholds,
    /// Thresholds for stability.
    #[serde(default)]
    pub instability: InstabilityThresholds,
    /// Thresholds for distance from the main sequence.
    #[serde(default)]
    pub distance: DistanceThresholds,
}

/// Top-level structure for configuration files.
#[derive(Debug, Clone, Deserialize, Serialize, Default)]
#[serde(deny_unknown_fields)]
pub struct Config {
    /// Threshold configuration for metric evaluation.
    #[serde(default)]
    pub evaluation: EvaluationThresholds,
}

/// Thresholds used when categorising a crate as abstract or concrete.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct AbstractionThresholds {
    /// Minimum abstraction considered abstract.
    #[serde(default = "default_abstract_min")]
    pub abstract_min: f64,
    /// Maximum abstraction considered concrete.
    #[serde(default = "default_concrete_max")]
    pub concrete_max: f64,
    /// What stands for abstraction: it is classified with the two thresholds
    /// above and it gives the distance from the main sequence.
    #[serde(default)]
    pub measure: AbstractionMeasure,
}

fn default_abstract_min() -> f64 {
    0.7
}

fn default_concrete_max() -> f64 {
    0.3
}

impl Default for AbstractionThresholds {
    fn default() -> Self {
        Self {
            abstract_min: default_abstract_min(),
            concrete_max: default_concrete_max(),
            measure: AbstractionMeasure::default(),
        }
    }
}

/// Thresholds used to evaluate relational cohesion.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CohesionThresholds {
    /// Values greater than this are considered highly cohesive.
    #[serde(default = "default_high_gt")]
    pub high_gt: f64,
}

fn default_high_gt() -> f64 {
    1.0
}

impl Default for CohesionThresholds {
    fn default() -> Self {
        Self {
            high_gt: default_high_gt(),
        }
    }
}

/// Thresholds used to categorise crate stability.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InstabilityThresholds {
    /// Minimum ratio considered unstable.
    #[serde(default = "default_unstable_min")]
    pub unstable_min: f64,
    /// Maximum ratio considered stable.
    #[serde(default = "default_stable_max")]
    pub stable_max: f64,
}

fn default_unstable_min() -> f64 {
    0.7
}

fn default_stable_max() -> f64 {
    0.3
}

impl Default for InstabilityThresholds {
    fn default() -> Self {
        Self {
            unstable_min: default_unstable_min(),
            stable_max: default_stable_max(),
        }
    }
}

/// Thresholds for evaluating distance from the main sequence.
#[derive(Debug, Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct DistanceThresholds {
    /// Maximum normalised distance considered good.
    #[serde(default = "default_good_max")]
    pub good_max: f64,
    /// Minimum normalised distance considered bad.
    #[serde(default = "default_bad_min")]
    pub bad_min: f64,
}

fn default_good_max() -> f64 {
    0.4
}

fn default_bad_min() -> f64 {
    0.6
}

impl Default for DistanceThresholds {
    fn default() -> Self {
        Self {
            good_max: default_good_max(),
            bad_min: default_bad_min(),
        }
    }
}

/// Evaluate a set of metrics using the library's default thresholds.
///
/// This is a convenience wrapper around [`evaluate_metrics_with`].
/// Thresholds loosely follow the metrics described in Robert C. Martin's
/// *Agile Software Development*.
pub fn evaluate_metrics(m: &Metrics) -> Evaluation {
    evaluate_metrics_with(m, &EvaluationThresholds::default())
}

/// Evaluate metrics using custom thresholds.
pub fn evaluate_metrics_with(m: &Metrics, t: &EvaluationThresholds) -> Evaluation {
    let a = m.abstraction(t.abstraction.measure);
    let a_label = if a >= t.abstraction.abstract_min {
        AbstractionEval::Abstract
    } else if a <= t.abstraction.concrete_max {
        AbstractionEval::Concrete
    } else {
        AbstractionEval::Mixed
    };

    let h_label = if m.h > t.cohesion.high_gt {
        CohesionEval::High
    } else {
        CohesionEval::Low
    };

    let i_label = if m.i >= t.instability.unstable_min {
        StabilityEval::Unstable
    } else if m.i <= t.instability.stable_max {
        StabilityEval::Stable
    } else {
        StabilityEval::Moderate
    };

    let d_label = if m.d_prime <= t.distance.good_max {
        DistanceEval::Good
    } else if m.d_prime >= t.distance.bad_min {
        if a + m.i - 1.0 >= 0.0 {
            DistanceEval::Useless
        } else {
            DistanceEval::Painful
        }
    } else {
        DistanceEval::Balanced
    };

    Evaluation {
        a: a_label,
        h: h_label,
        i: i_label,
        d_prime: d_label,
    }
}

/// Detailed analysis results for a single crate.
#[derive(Debug, Serialize, Clone)]
pub struct CrateDetail {
    /// Whether the crate is part of the workspace or external.
    pub kind: CrateKind,
    /// Raw metrics computed for the crate.
    pub metrics: Metrics,
    /// Qualitative evaluation of the metrics.
    pub evaluation: Evaluation,
    /// Types, free functions and macros defined within the crate.
    pub classes: Vec<ClassInfo>,
    /// Mapping of symbols to the symbols they depend on within the crate.
    pub internal_depends_on: BTreeMap<String, Vec<String>>,
    /// Inverse mapping of [`internal_depends_on`].
    pub internal_depended_by: BTreeMap<String, Vec<String>>,
    /// External dependencies keyed by source symbol and destination crate.
    pub external_depends_on: BTreeMap<String, BTreeMap<String, Vec<String>>>,
    /// External dependents keyed by target symbol and source crate.
    pub external_depended_by: BTreeMap<String, BTreeMap<String, Vec<String>>>,
}

/// Traverse parsed syntax trees and collect types, free functions and macros, counting traits.
///
/// Returns a mapping from definition name to [`ClassKind`] together with the number of
/// trait definitions encountered. Items marked as tests are ignored.
pub fn collect_defined(files: &[File]) -> (HashMap<String, ClassKind>, usize) {
    let classes = analysis::definitions(files);
    let traits = classes
        .values()
        .filter(|kind| matches!(kind, ClassKind::Trait))
        .count();
    (classes, traits)
}

/// Map (owner, method) pairs to the return type name found in the syntax.
pub fn collect_methods(files: &[File]) -> HashMap<(String, String), String> {
    let mut methods = HashMap::new();
    walk_crate_items(files, |item| {
        let mut add = |owner: &syn::Ident, sig: &syn::Signature, attrs: &[syn::Attribute]| {
            if let syn::ReturnType::Type(_, output) = &sig.output {
                if !has_test_attr(attrs) {
                    if let Some(ty) = return_type_name(output, owner) {
                        methods.insert((owner.to_string(), sig.ident.to_string()), ty);
                    }
                }
            }
        };
        match item {
            syn::Item::Impl(item) => {
                if let syn::Type::Path(owner) = &*item.self_ty {
                    if let Some(owner) = owner.path.segments.last() {
                        for method in &item.items {
                            if let syn::ImplItem::Fn(method) = method {
                                add(&owner.ident, &method.sig, &method.attrs);
                            }
                        }
                    }
                }
            }
            syn::Item::Trait(item) => {
                for method in &item.items {
                    if let syn::TraitItem::Fn(method) = method {
                        add(&item.ident, &method.sig, &method.attrs);
                    }
                }
            }
            _ => {}
        }
    });
    methods
}

fn return_type_name(ty: &syn::Type, owner: &syn::Ident) -> Option<String> {
    match ty {
        syn::Type::Path(path) => {
            let last = path.path.segments.last()?;
            if let syn::PathArguments::AngleBracketed(args) = &last.arguments {
                if let Some(name) = args.args.iter().find_map(|arg| match arg {
                    syn::GenericArgument::Type(ty) => return_type_name(ty, owner),
                    _ => None,
                }) {
                    return Some(name);
                }
            }
            let name = if last.ident == "Self" {
                owner
            } else {
                &last.ident
            };
            Some(name.to_string())
        }
        syn::Type::Reference(ty) => return_type_name(&ty.elem, owner),
        syn::Type::Ptr(ty) => return_type_name(&ty.elem, owner),
        syn::Type::Paren(ty) => return_type_name(&ty.elem, owner),
        syn::Type::Group(ty) => return_type_name(&ty.elem, owner),
        syn::Type::TraitObject(ty) => ty.bounds.iter().find_map(bound_name),
        syn::Type::ImplTrait(ty) => ty.bounds.iter().find_map(bound_name),
        _ => None,
    }
}

fn bound_name(bound: &syn::TypeParamBound) -> Option<String> {
    let syn::TypeParamBound::Trait(bound) = bound else {
        return None;
    };
    Some(bound.path.segments.last()?.ident.to_string())
}

/// Collect the syntactic names of the supertraits declared by each trait.
pub fn collect_trait_bounds(files: &[File]) -> HashMap<String, Vec<String>> {
    let mut bounds = HashMap::new();
    walk_crate_items(files, |item| {
        if let syn::Item::Trait(item) = item {
            bounds.insert(
                item.ident.to_string(),
                item.supertraits.iter().filter_map(bound_name).collect(),
            );
        }
    });
    bounds
}

/// Collect named re-exports from the supplied crate names.
///
/// Each entry maps the local name to its originating crate and identifier.
pub fn collect_reexports(
    files: &[File],
    workspace: &HashSet<String>,
) -> HashMap<String, (String, String)> {
    let mut reexports = HashMap::new();
    walk_crate_items(files, |item| {
        if let syn::Item::Use(item) = item {
            if !matches!(item.vis, syn::Visibility::Inherited) {
                analysis::visit_imports(&item.tree, &mut Vec::new(), &mut |path, alias| {
                    if let (Some(root), Some(alias)) = (path.first(), alias) {
                        if workspace.contains(root) {
                            if let Some(name) = path.last() {
                                reexports.insert(alias, (root.clone(), name.clone()));
                            }
                        }
                    }
                });
            }
        }
    });
    reexports
}

fn walk_crate_items(files: &[File], mut visit: impl FnMut(&syn::Item)) {
    fn walk(items: &[syn::Item], visit: &mut impl FnMut(&syn::Item)) {
        for item in items {
            if has_test_attr(source::item_attrs(item)) {
                continue;
            }
            visit(item);
            if let syn::Item::Mod(item) = item {
                if let Some((_, items)) = &item.content {
                    walk(items, visit);
                }
            }
        }
    }

    for file in files {
        if !has_test_attr(&file.attrs) {
            walk(&file.items, &mut visit);
        }
    }
}

/// Parse a package's source files and compute metrics with the standalone analyzer.
pub fn analyze_package(
    package: &cargo_metadata::Package,
    workspace_types: &HashSet<String>,
) -> Result<Metrics, Box<dyn std::error::Error>> {
    let host = source::Host::detect();
    let features = source::default_features(package);
    let anyhow_aliases = workspace::anyhow_aliases(package, &features, &host);
    let cfg = source::Cfg {
        features: Some(features),
        host: Some(&host),
    };
    let targets = source::parse_targets(package, &cfg)?;
    let input = analysis::CrateInput {
        name: package.name.to_string(),
        kind: CrateKind::Workspace,
        library: targets
            .iter()
            .position(|(target, _)| source::is_library(target)),
        targets: targets
            .iter()
            .map(|(target, file)| analysis::TargetInput {
                name: target.name.clone(),
                files: vec![file],
            })
            .collect(),
        dependencies: HashMap::new(),
        anyhow_aliases,
    };
    Ok(analysis::analyze(
        &[input],
        &EvaluationThresholds::default(),
        workspace_types,
        Some(&host),
        None,
    )
    .pop()
    .expect("one result for the package")
    .metrics)
}

/// Analyze syntax trees sharing a crate root to produce package metrics.
///
/// The standalone API can identify external classes by name through `workspace_types`.
/// Use [analyze_cargo_packages] to resolve dependencies with Cargo package identities.
pub fn analyze_files(files: &[File], workspace_types: &HashSet<String>) -> Metrics {
    analysis::legacy(
        [("", files)],
        workspace_types,
        &EvaluationThresholds::default(),
    )
    .remove("")
    .unwrap()
    .metrics
}

/// Analyse multiple crates together so cross-crate dependencies can be counted.
pub fn analyze_workspace(crates: &[(String, Vec<File>)]) -> HashMap<String, Metrics> {
    analyze_workspace_with_thresholds(crates, &EvaluationThresholds::default())
}

/// Analyse multiple crates together using custom evaluation thresholds.
pub fn analyze_workspace_with_thresholds(
    crates: &[(String, Vec<File>)],
    thresholds: &EvaluationThresholds,
) -> HashMap<String, Metrics> {
    analyze_workspace_details_with_thresholds(crates, thresholds)
        .into_iter()
        .map(|(name, detail)| (name, detail.metrics))
        .collect()
}

/// Produce full [CrateDetail] information for multiple crates.
pub fn analyze_workspace_details(crates: &[(String, Vec<File>)]) -> HashMap<String, CrateDetail> {
    analyze_workspace_details_with_thresholds(crates, &EvaluationThresholds::default())
}

/// Analyze syntax trees grouped by crate, with files in each group sharing a root.
///
/// Use [analyze_cargo_packages] for separate library and binary roots and
/// dependencies declared under Cargo aliases.
pub fn analyze_workspace_details_with_thresholds(
    crates: &[(String, Vec<File>)],
    thresholds: &EvaluationThresholds,
) -> HashMap<String, CrateDetail> {
    analysis::legacy(
        crates
            .iter()
            .map(|(name, files)| (name.as_str(), files.as_slice())),
        &HashSet::new(),
        thresholds,
    )
}

/// Detect cycles in the crate dependency graph.
///
/// The returned vector contains one entry per cycle; each entry is a list of
/// crate names in the order they appear in the cycle. Internally uses
/// Tarjan's strongly connected components algorithm.
pub fn dependency_cycles(details: &HashMap<String, CrateDetail>) -> Vec<Vec<String>> {
    // Build adjacency list of crate -> crates it depends on
    // Ordered containers make the reported cycles deterministic.
    let mut graph: BTreeMap<String, BTreeSet<String>> = BTreeMap::new();
    for (name, detail) in details {
        let entry = graph.entry(name.clone()).or_default();
        for map in detail.external_depends_on.values() {
            for krate in map.keys() {
                entry.insert(krate.clone());
            }
        }
    }

    let graph: BTreeMap<String, Vec<String>> = graph
        .into_iter()
        .map(|(k, v)| (k, v.into_iter().collect()))
        .collect();

    #[allow(clippy::too_many_arguments)]
    fn strongconnect(
        v: &String,
        index: &mut usize,
        stack: &mut Vec<String>,
        indices: &mut HashMap<String, usize>,
        lowlink: &mut HashMap<String, usize>,
        on_stack: &mut HashSet<String>,
        graph: &BTreeMap<String, Vec<String>>,
        result: &mut Vec<Vec<String>>,
    ) {
        indices.insert(v.clone(), *index);
        lowlink.insert(v.clone(), *index);
        *index += 1;
        stack.push(v.clone());
        on_stack.insert(v.clone());

        if let Some(neigh) = graph.get(v) {
            for w in neigh {
                if !indices.contains_key(w) {
                    strongconnect(w, index, stack, indices, lowlink, on_stack, graph, result);
                    let lw = *lowlink.get(w).unwrap();
                    let lv = *lowlink.get(v).unwrap();
                    if lw < lv {
                        lowlink.insert(v.clone(), lw);
                    }
                } else if on_stack.contains(w) {
                    let iw = *indices.get(w).unwrap();
                    let lv = *lowlink.get(v).unwrap();
                    if iw < lv {
                        lowlink.insert(v.clone(), iw);
                    }
                }
            }
        }

        if indices.get(v) == lowlink.get(v) {
            let mut scc = Vec::new();
            while let Some(w) = stack.pop() {
                on_stack.remove(&w);
                scc.push(w.clone());
                if &w == v {
                    break;
                }
            }
            if scc.len() > 1 {
                scc.reverse();
                result.push(scc);
            }
        }
    }

    let mut index = 0usize;
    let mut stack = Vec::new();
    let mut indices: HashMap<String, usize> = HashMap::new();
    let mut lowlink: HashMap<String, usize> = HashMap::new();
    let mut on_stack: HashSet<String> = HashSet::new();
    let mut result_vec = Vec::new();

    for v in graph.keys() {
        if !indices.contains_key(v) {
            strongconnect(
                v,
                &mut index,
                &mut stack,
                &mut indices,
                &mut lowlink,
                &mut on_stack,
                &graph,
                &mut result_vec,
            );
        }
    }

    result_vec
}

#[cfg(test)]
mod tests {
    use super::{
        analyze_cargo_packages, analyze_files, analyze_package, analyze_workspace,
        analyze_workspace_details, collect_defined, collect_methods, collect_reexports,
        collect_trait_bounds, dependency_cycles, evaluate_metrics, parse_package, AbstractionEval,
        CohesionEval, DistanceEval, EvaluationThresholds, Metrics, StabilityEval,
    };
    use std::collections::HashSet;

    #[test]
    fn simple_metrics() {
        let src = r#"
            pub struct A {
                b: B,
                map: std::collections::HashMap<String, String>,
            }
            pub struct B;
            pub trait MyTrait {
                fn do_it(&self, a: A);
            }
        "#;
        let file: syn::File = syn::parse_str(src).unwrap();
        let defs = collect_defined(std::slice::from_ref(&file));
        let workspace: HashSet<String> = defs.0.keys().cloned().collect();
        let metrics = analyze_files(&[file], &workspace);
        assert_eq!(metrics.n, 3);
        assert_eq!(metrics.ca, 0);
        assert_eq!(metrics.ce, 0); // HashMap is outside workspace
        assert!((metrics.h - ((2.0 + 1.0) / 3.0)).abs() < 1e-6);
        assert!((metrics.a - (1.0 / 3.0)).abs() < 1e-6);
        // With no cross-crate dependencies, instability is defined as zero
        assert!(metrics.i.abs() < 1e-6);
    }

    #[test]
    fn cross_crate_metrics() {
        let src_a = "pub struct A;";
        let src_b = "pub struct B { a: crate_a::A }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];
        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(a_info.metrics.ca, 1);
        assert_eq!(a_info.metrics.ce, 0);
        assert_eq!(b_info.metrics.ce, 1);

        assert!(b_info
            .external_depends_on
            .get("B")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"A".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("A")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"B".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn detailed_info() {
        let src_a = "pub struct A;";
        let src_b = "pub struct B { a: crate_a::A }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];
        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        assert_eq!(a_info.classes.len(), 1);
        assert_eq!(a_info.classes[0].name, "A");
        assert!(a_info
            .external_depended_by
            .get("A")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"B".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn a_effective_is_the_share_of_incoming_dependencies_on_traits() {
        // crate_a offers one trait among four definitions (a = 0.25). crate_b reaches
        // it three times: twice through the trait, once through a struct.
        let src_a = "pub trait Port {} pub struct Real; pub struct Unused; pub fn helper() {}";
        let src_b = "use crate_a::{Port, Real};
            pub struct ViaTrait<P: Port>(P);
            pub struct AlsoViaTrait(Box<dyn Port>);
            pub struct Direct(Real);";
        let src_c = "pub struct Alone;";

        let crates = vec![
            ("crate_a".to_string(), vec![syn::parse_str(src_a).unwrap()]),
            ("crate_b".to_string(), vec![syn::parse_str(src_b).unwrap()]),
            ("crate_c".to_string(), vec![syn::parse_str(src_c).unwrap()]),
        ];
        let info = analyze_workspace_details(&crates);

        let a = &info["crate_a"].metrics;
        assert!((a.a - 0.25).abs() < 1e-6);
        assert!((a.a_effective - 2.0 / 3.0).abs() < 1e-6);
        // Nothing depends on these, so there is no use to measure: a_effective is a.
        assert_eq!(
            info["crate_b"].metrics.a_effective,
            info["crate_b"].metrics.a
        );
        assert_eq!(info["crate_c"].metrics.a_effective, 0.0);
    }

    #[test]
    fn trait_bound_dependency() {
        let src_a = "pub trait Foo {}";
        let src_b = "use crate_a::Foo; pub struct Bar<U: Foo>(U);";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(a_info.metrics.ca, 1);
        assert_eq!(b_info.metrics.ce, 1);

        assert!(b_info
            .external_depends_on
            .get("Bar")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Foo".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("Foo")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Bar".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn reexported_dependency_counts_as_external() {
        let src_infra = r#"
            pub mod repo {
                pub struct HashDB;
            }
        "#;
        let src_sample = r#"
            pub mod repository {
                pub use infra::repo::HashDB;
            }
        "#;
        let src_app = r#"
            use sample::repository::HashDB;

            pub struct App(HashDB);
        "#;

        let file_infra: syn::File = syn::parse_str(src_infra).unwrap();
        let file_sample: syn::File = syn::parse_str(src_sample).unwrap();
        let file_app: syn::File = syn::parse_str(src_app).unwrap();

        let crates = vec![
            ("infra".to_string(), vec![file_infra.clone()]),
            ("sample".to_string(), vec![file_sample.clone()]),
            ("app".to_string(), vec![file_app.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let app_info = info.get("app").unwrap();

        assert_eq!(app_info.metrics.ce, 1);
        assert!(app_info
            .external_depends_on
            .get("App")
            .and_then(|m| m.get("infra"))
            .map(|v| v.contains(&"HashDB".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn unique_counts() {
        let src_a = "pub struct A;";
        let src_b = "pub struct B { a1: crate_a::A, a2: crate_a::A }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];
        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);

        assert!(b_info
            .external_depends_on
            .get("B")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.len() == 1 && v.contains(&"A".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("A")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.len() == 1 && v.contains(&"B".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn same_name_internal_external_dependency() {
        let src_a = "pub struct Foo;";
        let src_b = "pub struct Foo; pub struct Bar { ext: crate_a::Foo, int: Foo }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let b_info = info.get("crate_b").unwrap();

        assert!(b_info
            .internal_depends_on
            .get("Bar")
            .map(|v| v.contains(&"Foo".to_string()))
            .unwrap_or(false));
        assert!(b_info
            .external_depends_on
            .get("Bar")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Foo".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn same_name_external_dependency_is_not_dropped() {
        let src_a = "pub struct RuntimeMode;";
        let src_b = r#"
            #[allow(non_snake_case)]
            pub fn RuntimeMode() -> crate_a::RuntimeMode {
                crate_a::RuntimeMode
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("RuntimeMode")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"RuntimeMode".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn free_function_dependency_counts_function_symbol() {
        let src_a = "pub fn helper() {}";
        let src_b = "fn main() { crate_a::helper(); }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"helper".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn aliased_free_function_dependency_uses_original_symbol() {
        let src_a = "pub fn helper() {}";
        let src_b = "use crate_a::helper as h; fn main() { h(); }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"helper".to_string()) && !v.contains(&"h".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn aliased_type_dependency_uses_original_symbol() {
        let src_a = "pub struct Foo;";
        let src_b = "use crate_a::Foo as Bar; fn main() { let _ = Bar; let _ = Bar; }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Foo".to_string()) && !v.contains(&"Bar".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn aliased_associated_call_dependency_uses_original_symbol() {
        let src_a = "pub struct Foo; impl Foo { pub fn new() -> Self { Foo } }";
        let src_b = "use crate_a::Foo as Bar; fn main() { let _ = Bar::new(); }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Foo".to_string()) && !v.contains(&"Bar".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn imported_module_function_dependency_uses_called_symbol() {
        let src_a = "pub mod mod1 { pub fn helper() {} }";
        let src_b = "use crate_a::mod1; fn main() { mod1::helper(); }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"helper".to_string()) && !v.contains(&"mod1".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn imported_module_type_dependency_uses_defined_symbol() {
        let src_a = "pub mod foo { pub struct Foo; } pub use foo::Foo;";
        let src_b = "use crate_a::foo; fn main() { let _: foo::Foo; }";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Foo".to_string()) && !v.contains(&"foo".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn const_dependency_counts_const_symbol() {
        let src_a = "pub const VALUE: u32 = 1;";
        let src_b = "pub const OTHER: u32 = crate_a::VALUE;";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert!(b_info
            .external_depends_on
            .get("OTHER")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"VALUE".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn same_name_module_reexport_is_not_self_external_dependency() {
        let src = r#"
            mod app {
                pub fn run() {}
            }

            pub use app::run;

            pub struct Dispatch;

            impl Dispatch {
                pub fn dispatch() {
                    run();
                }
            }
        "#;

        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("app".to_string(), vec![file])];

        let info = analyze_workspace_details(&crates);
        let app_info = info.get("app").unwrap();

        assert_eq!(app_info.metrics.ce, 0);
        assert!(app_info.external_depends_on.is_empty());
        assert!(dependency_cycles(&info).is_empty());
    }

    #[test]
    fn method_call_dependency() {
        let src_a = r#"
            pub struct Dao;
            impl Dao {
                pub fn new() -> Self { Dao }
                pub fn delete(&self) {}
            }
        "#;
        let src_b = r#"
            pub struct Use;
            impl Use {
                pub fn run() {
                    crate_a::Dao::new().delete();
                }
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);

        assert!(b_info
            .external_depends_on
            .get("Use")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Dao".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("Dao")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Use".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn chained_method_call_dependency() {
        let src_a = r#"
            pub struct Dao;
            pub trait HaveDao {
                fn dao(&self) -> Dao;
            }
            impl Dao {
                pub fn delete(&self) {}
            }
        "#;
        let src_b = r#"
            use crate_a::{Dao, HaveDao};
            pub struct Use<D: HaveDao> { inner: D }
            impl<D: HaveDao> Use<D> {
                pub fn run(&self) {
                    self.inner.dao().delete();
                }
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(b_info.metrics.ca, 0);
        assert_eq!(a_info.metrics.ca, 1);

        let b_deps = b_info
            .external_depends_on
            .get("Use")
            .and_then(|m| m.get("crate_a"))
            .cloned()
            .unwrap_or_default();
        assert!(b_deps.contains(&"Dao".to_string()));
        assert!(b_deps.contains(&"HaveDao".to_string()));

        assert!(a_info
            .external_depended_by
            .get("Dao")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Use".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("HaveDao")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Use".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn dyn_trait_return() {
        let src_a = r#"
            pub trait Dao { fn delete(&self); }
            pub trait HaveDao { fn dao(&self) -> Box<dyn Dao>; }
        "#;
        let src_b = r#"
            use crate_a::{Dao, HaveDao};
            pub struct Use<D: HaveDao> { inner: D }
            impl<D: HaveDao> Use<D> {
                pub fn run(&self) {
                    self.inner.dao().delete();
                }
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);

        let b_deps = b_info
            .external_depends_on
            .get("Use")
            .and_then(|m| m.get("crate_a"))
            .cloned()
            .unwrap_or_default();
        assert!(b_deps.contains(&"Dao".to_string()));
        assert!(b_deps.contains(&"HaveDao".to_string()));

        assert!(a_info
            .external_depended_by
            .get("Dao")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Use".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn ignore_non_workspace_crate() {
        let src_a = "pub struct Tx;";
        let src_b = "use tx_rs::Tx; pub struct Use { t: Tx }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert!(b_info.external_depends_on.is_empty());
        assert!(a_info.external_depended_by.is_empty());
    }

    #[test]
    fn struct_usage_in_trait() {
        let src_a = r#"
            pub struct Paycheck;
            impl Paycheck { pub fn new() -> Self { Paycheck } }
        "#;
        let src_c = "pub struct Paycheck;";
        let src_b = r#"
            use crate_a::Paycheck;
            pub trait Payday {
                fn run(&self) {
                    self.run_tx(|_| {
                        let _ = Paycheck::new();
                    });
                }
                fn run_tx<F>(&self, f: F) where F: FnOnce(i32) {}
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
            ("crate_c".to_string(), vec![file_c.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert!(b_info
            .external_depends_on
            .get("Payday")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Paycheck".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("Paycheck")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"Payday".to_string()))
            .unwrap_or(false));
    }
    #[test]
    fn r_counts_unique_edges() {
        let src = "pub struct B; pub struct A { b1: B, b2: B }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 1);
        let deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        assert_eq!(deps.len(), 1);
        assert!(deps.contains(&"B".to_string()));
    }

    #[test]
    fn r_multiple_edges() {
        let src = "pub struct B; pub struct C { b1: B, b2: B } pub struct A { b: B, c: C }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 3);
        let a_deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        let c_deps = a.internal_depends_on.get("C").cloned().unwrap_or_default();
        assert!(a_deps.contains(&"B".to_string()));
        assert!(c_deps.contains(&"B".to_string()));
    }

    #[test]
    fn r_counts_method_body() {
        let src = "pub struct B; pub struct A; impl A { fn make() -> B { B } }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 1);
        let deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        assert_eq!(deps.len(), 1);
        assert!(deps.contains(&"B".to_string()));
    }

    #[test]
    fn r_counts_unqualified_associated_call_receiver() {
        let src = "pub struct B; pub struct A; impl B { fn new() -> Self { B } } impl A { fn make() { let _ = B::new(); } }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 1);
        let deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        assert_eq!(deps.len(), 1);
        assert!(deps.contains(&"B".to_string()));
    }

    #[test]
    fn r_counts_crate_qualified_associated_call_receiver() {
        let src = "pub struct B; pub struct A; impl B { fn new() -> Self { B } } impl A { fn make() { let _ = crate::B::new(); } }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 1);
        let deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        assert_eq!(deps.len(), 1);
        assert!(deps.contains(&"B".to_string()));
    }

    #[test]
    fn r_counts_self_qualified_associated_call_receiver() {
        let src = "pub struct B; pub struct A; impl B { fn new() -> Self { B } } impl A { fn make() { let _ = self::B::new(); } }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("crate_a".to_string(), vec![file.clone()])];
        let info = analyze_workspace_details(&crates);
        let a = info.get("crate_a").unwrap();
        assert_eq!(a.metrics.r, 1);
        let deps = a.internal_depends_on.get("A").cloned().unwrap_or_default();
        assert_eq!(deps.len(), 1);
        assert!(deps.contains(&"B".to_string()));
    }

    #[test]
    fn free_function_dependency() {
        let src_a = "pub struct Helper;";
        let src_b = "use crate_a::Helper; fn main() { let _ = Helper; }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);

        assert!(b_info
            .external_depends_on
            .get("main")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Helper".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("Helper")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"main".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn async_function_dependency() {
        let src_a = "pub struct Helper;";
        let src_b = "use crate_a::Helper; async fn run() { let _ = Helper; }";
        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);

        assert!(b_info
            .external_depends_on
            .get("run")
            .and_then(|m| m.get("crate_a"))
            .map(|v| v.contains(&"Helper".to_string()))
            .unwrap_or(false));
        assert!(a_info
            .external_depended_by
            .get("Helper")
            .and_then(|m| m.get("crate_b"))
            .map(|v| v.contains(&"run".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn inline_module_metrics() {
        let src = r#"
            mod foo {
                pub struct Foo;
            }
            pub mod bar {
                pub struct Bar;
            }

            pub struct Root {
                f: foo::Foo,
                b: bar::Bar,
            }
        "#;

        let file: syn::File = syn::parse_str(src).unwrap();
        let defs = collect_defined(std::slice::from_ref(&file));
        let workspace: HashSet<String> = defs.0.keys().cloned().collect();
        let metrics = analyze_files(&[file], &workspace);

        assert_eq!(metrics.n, 3);
        assert_eq!(metrics.r, 2);
        assert_eq!(metrics.ce, 0);
        assert_eq!(metrics.ca, 0);
    }

    #[test]
    fn macro_dependencies() {
        let src_a = r#"
            #[macro_export]
            macro_rules! my_macro {
                () => {};
            }
        "#;
        let src_b = r#"
            pub struct Use;
            impl Use {
                pub fn run() {
                    crate_a::my_macro!();
                }
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert_eq!(b_info.external_depends_on["Use"]["crate_a"], ["my_macro"]);
    }

    #[test]
    fn glob_import_dependency() {
        let src_a = r#"
            pub struct Foo;
        "#;
        let src_b = r#"
            use crate_a::*;
            pub struct Use(Foo);
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
    }

    #[test]
    fn top_level_macro_invocation() {
        let src_a = r#"
            #[macro_export]
            macro_rules! my_macro {
                () => {};
            }
        "#;
        let src_b = r#"
            use crate_a::*;
            my_macro!();
            fn main() {}
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert_eq!(a_info.metrics.n, 0);
        assert_eq!(a_info.classes[0].name, "my_macro");
        assert!(b_info.external_depends_on.is_empty());
    }

    #[test]
    fn const_dependency() {
        let src_a = r#"
            pub enum Buz { X }
        "#;
        let src_b = r#"
            pub const FOO: &crate_a::Buz = &crate_a::Buz::X;
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert_eq!(b_info.external_depends_on["FOO"]["crate_a"], ["Buz"]);
    }

    #[test]
    fn import_const_dependency() {
        let src_a = r#"
            pub mod foo {
                pub enum Foo { A }
            }
        "#;
        let src_c = r#"
            use crate_a::foo;
            pub const X: foo::Foo = foo::Foo::A;
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_c".to_string(), vec![file_c.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let c_info = info.get("crate_c").unwrap();

        assert_eq!(c_info.metrics.ce, 0);
        assert_eq!(a_info.metrics.ca, 0);
        assert_eq!(c_info.external_depends_on["X"]["crate_a"], ["Foo"]);
    }

    #[test]
    fn evaluate_metrics_thresholds() {
        let m = Metrics {
            r: 0,
            n: 0,
            h: 1.1,
            ca: 0,
            ce: 0,
            a: 0.8,
            a_effective: 0.8,
            i: 0.8,
            d: 0.0,
            d_prime: 0.7,
        };
        let eval = evaluate_metrics(&m);
        assert!(matches!(eval.a, AbstractionEval::Abstract));
        assert!(matches!(eval.h, CohesionEval::High));
        assert!(matches!(eval.i, StabilityEval::Unstable));
        assert!(matches!(eval.d_prime, DistanceEval::Useless));

        let m = Metrics {
            r: 0,
            n: 0,
            h: 0.8,
            ca: 0,
            ce: 0,
            a: 0.2,
            a_effective: 0.2,
            i: 0.2,
            d: 0.0,
            d_prime: 0.7,
        };
        let eval = evaluate_metrics(&m);
        assert!(matches!(eval.a, AbstractionEval::Concrete));
        assert!(matches!(eval.h, CohesionEval::Low));
        assert!(matches!(eval.i, StabilityEval::Stable));
        assert!(matches!(eval.d_prime, DistanceEval::Painful));

        let m = Metrics {
            r: 0,
            n: 0,
            h: 1.0,
            ca: 0,
            ce: 0,
            a: 0.5,
            a_effective: 0.5,
            i: 0.5,
            d: 0.0,
            d_prime: 0.5,
        };
        let eval = evaluate_metrics(&m);
        assert!(matches!(eval.a, AbstractionEval::Mixed));
        assert!(matches!(eval.h, CohesionEval::Low));
        assert!(matches!(eval.i, StabilityEval::Moderate));
        assert!(matches!(eval.d_prime, DistanceEval::Balanced));

        let m = Metrics {
            r: 0,
            n: 0,
            h: 1.0,
            ca: 0,
            ce: 0,
            a: 0.5,
            a_effective: 0.5,
            i: 0.5,
            d: 0.0,
            d_prime: 0.3,
        };
        let eval = evaluate_metrics(&m);
        assert!(matches!(eval.d_prime, DistanceEval::Good));
    }

    #[test]
    fn detects_two_crate_cycle() {
        let src_a = "use crate_b::B; pub struct A(B);";
        let src_b = "use crate_a::A; pub struct B(A);";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
        ];

        let info = analyze_workspace_details(&crates);
        let cycles = dependency_cycles(&info);
        assert_eq!(cycles.len(), 1);
        let cyc = &cycles[0];
        assert!(cyc.contains(&"crate_a".to_string()));
        assert!(cyc.contains(&"crate_b".to_string()));
    }

    #[test]
    fn detects_three_crate_cycle() {
        let src_a = "use crate_b::B; pub struct A(B);";
        let src_b = "use crate_c::C; pub struct B(C);";
        let src_c = "use crate_a::A; pub struct C(A);";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
            ("crate_c".to_string(), vec![file_c]),
        ];

        let info = analyze_workspace_details(&crates);
        let cycles = dependency_cycles(&info);
        assert_eq!(cycles.len(), 1);
        let cyc = &cycles[0];
        assert!(cyc.contains(&"crate_a".to_string()));
        assert!(cyc.contains(&"crate_b".to_string()));
        assert!(cyc.contains(&"crate_c".to_string()));
    }

    #[test]
    fn details_are_sorted_for_stable_output() {
        let src = "pub struct Zeta; pub struct Alpha; pub enum Mid { A(Zeta), B(Alpha) }";
        let file: syn::File = syn::parse_str(src).unwrap();
        let crates = vec![("c".to_string(), vec![file])];

        let info = analyze_workspace_details(&crates);
        let detail = info.get("c").unwrap();
        let names: Vec<&str> = detail.classes.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["Alpha", "Mid", "Zeta"]);
        assert_eq!(
            detail.internal_depends_on.get("Mid").unwrap(),
            &["Alpha".to_string(), "Zeta".to_string()]
        );
    }

    #[test]
    fn three_crate_cycle_order_is_deterministic() {
        let srcs = [
            ("crate_c", "use crate_a::A; pub struct C(A);"),
            ("crate_a", "use crate_b::B; pub struct A(B);"),
            ("crate_b", "use crate_c::C; pub struct B(C);"),
        ];
        let crates: Vec<_> = srcs
            .iter()
            .map(|(n, s)| (n.to_string(), vec![syn::parse_str::<syn::File>(s).unwrap()]))
            .collect();

        let info = analyze_workspace_details(&crates);
        assert_eq!(
            dependency_cycles(&info),
            vec![vec![
                "crate_a".to_string(),
                "crate_b".to_string(),
                "crate_c".to_string()
            ]]
        );
    }

    #[test]
    fn unrelated_crate_not_included() {
        let src_a = "use crate_b::B; pub struct A(B);";
        let src_b = "use crate_a::A; pub struct B(A);";
        let src_c = "pub struct C;";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
            ("crate_c".to_string(), vec![file_c]),
        ];

        let info = analyze_workspace_details(&crates);
        let cycles = dependency_cycles(&info);
        assert_eq!(cycles.len(), 1);
        let cyc = &cycles[0];
        assert!(cyc.contains(&"crate_a".to_string()));
        assert!(cyc.contains(&"crate_b".to_string()));
        assert!(!cyc.contains(&"crate_c".to_string()));
    }

    #[test]
    fn detects_cycle_via_method_calls() {
        let src_a = r#"
            pub struct A;
            impl A {
                pub fn call_b() {
                    crate_b::B::bar();
                }
                pub fn bar() {}
            }
        "#;
        let src_b = r#"
            pub struct B;
            impl B {
                pub fn bar() {
                    crate_a::A::call_b();
                }
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
        ];

        let info = analyze_workspace_details(&crates);
        let cycles = dependency_cycles(&info);
        assert_eq!(cycles.len(), 1);
        let cyc = &cycles[0];
        assert!(cyc.contains(&"crate_a".to_string()));
        assert!(cyc.contains(&"crate_b".to_string()));
    }

    #[test]
    fn parse_package_ignores_tests_dir() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("pkg/src")).unwrap();
        std::fs::create_dir_all(dir.path().join("pkg/tests")).unwrap();
        std::fs::write(
            dir.path().join("pkg/Cargo.toml"),
            "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("pkg/src/lib.rs"), "pub struct Foo;\n").unwrap();
        std::fs::write(
            dir.path().join("pkg/tests/integration.rs"),
            "pub struct Bar;\n",
        )
        .unwrap();
        let metadata = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path().join("pkg"))
            .exec()
            .unwrap();
        let package = metadata.packages.first().unwrap();
        let files = parse_package(package).unwrap();
        assert_eq!(files.len(), 1);
    }

    #[test]
    fn lib_and_main_dependency() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("dep/src")).unwrap();
        std::fs::write(
            dir.path().join("dep/Cargo.toml"),
            "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("dep/src/lib.rs"), "pub struct Dep;\n").unwrap();

        std::fs::create_dir_all(dir.path().join("app/src")).unwrap();
        std::fs::write(
            dir.path().join("app/Cargo.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = { path = \"../dep\" }\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("app/src/lib.rs"), "pub struct App;\n").unwrap();
        std::fs::write(
            dir.path().join("app/src/main.rs"),
            "use dep::Dep; fn main() { let _ = Dep; }\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[workspace]\nmembers = [\"app\", \"dep\"]\n",
        )
        .unwrap();

        let metadata = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path())
            .exec()
            .unwrap();
        let mut crates = Vec::new();
        for pkg in &metadata.packages {
            crates.push((pkg.name.as_str().to_string(), parse_package(pkg).unwrap()));
        }

        let info = analyze_workspace_details(&crates);
        assert_eq!(info["app"].metrics.ce, 1);
        assert_eq!(info["dep"].metrics.ca, 1);
        assert_eq!(info["app"].external_depends_on["main"]["dep"], ["Dep"]);
    }

    #[test]
    fn path_dep_import_dependency() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("a/src")).unwrap();
        std::fs::create_dir_all(dir.path().join("b/c/src")).unwrap();
        std::fs::create_dir_all(dir.path().join("b/src")).unwrap();

        std::fs::write(
            dir.path().join("a/Cargo.toml"),
            "[package]\nname = \"a\"\nversion = \"0.1.0\"\nedition = \"2024\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("a/src/lib.rs"), "pub mod foo;\n").unwrap();
        std::fs::write(
            dir.path().join("a/src/foo.rs"),
            "#[derive(Debug)]\npub enum Foo { A }\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("b/Cargo.toml"),
            "[package]\nname = \"b\"\nversion = \"0.1.0\"\nedition = \"2024\"\n\n[dependencies]\na = { path = \"../a\" }\nc = { path = \"./c\" }\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("b/src/lib.rs"), "pub use c;\n").unwrap();

        std::fs::write(
            dir.path().join("b/c/Cargo.toml"),
            "[package]\nname = \"c\"\nversion = \"0.1.0\"\nedition = \"2024\"\n\n[dependencies]\na = { path = \"../../a\" }\n",
        )
        .unwrap();
        std::fs::write(
            dir.path().join("b/c/src/lib.rs"),
            "use a::foo;\npub const X: foo::Foo = foo::Foo::A;\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[workspace]\nmembers = [\"a\", \"b\"]\nresolver = \"3\"\n",
        )
        .unwrap();

        let metadata = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path())
            .exec()
            .unwrap();
        let mut crates = Vec::new();
        for pkg in &metadata.packages {
            crates.push((pkg.name.as_str().to_string(), parse_package(pkg).unwrap()));
        }

        let info = analyze_workspace_details(&crates);
        assert_eq!(info["c"].metrics.ce, 0);
        assert_eq!(info["a"].metrics.ca, 0);
        assert_eq!(info["c"].external_depends_on["X"]["a"], ["Foo"]);
    }

    #[test]
    fn external_crate_alias() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        let external = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(external.path().join("src")).unwrap();
        std::fs::write(
            external.path().join("Cargo.toml"),
            "[package]\nname = \"foo_bar\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(external.path().join("src/lib.rs"), "pub struct FooBar;\n").unwrap();

        std::fs::create_dir(dir.path().join("app")).unwrap();
        std::fs::create_dir(dir.path().join("app/src")).unwrap();
        std::fs::write(
            dir.path().join("app/Cargo.toml"),
            format!(
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nfoo_bar = {{ path = \"{}\" }}\n",
                external.path().display()
            ),
        )
        .unwrap();
        std::fs::write(
            dir.path().join("app/src/lib.rs"),
            "use foo_bar as foo; pub struct App { d: foo::FooBar }\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[workspace]\nmembers = [\"app\"]\n",
        )
        .unwrap();

        let metadata_app = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path().join("app"))
            .exec()
            .unwrap();
        let app_pkg = metadata_app.packages.first().unwrap();
        let app_files = parse_package(app_pkg).unwrap();

        let metadata_dep = MetadataCommand::new()
            .no_deps()
            .current_dir(external.path())
            .exec()
            .unwrap();
        let dep_pkg = metadata_dep.packages.first().unwrap();
        let dep_files = parse_package(dep_pkg).unwrap();

        let crates = vec![
            ("app".to_string(), app_files),
            ("foo_bar".to_string(), dep_files),
        ];

        let info = analyze_workspace_details(&crates);
        let app = info.get("app").unwrap();
        let dep = info.get("foo_bar").unwrap();
        assert_eq!(app.metrics.ce, 1);
        assert_eq!(dep.metrics.ca, 1);
        assert_eq!(dep.metrics.ce, 0);
        assert!(app
            .external_depends_on
            .get("App")
            .and_then(|m| m.get("foo_bar"))
            .map(|v| v.contains(&"FooBar".to_string()))
            .unwrap_or(false));
    }

    #[test]
    fn type_alias_dependency() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("a/src")).unwrap();
        std::fs::write(
            dir.path().join("a/Cargo.toml"),
            "[package]\nname = \"a\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("a/src/lib.rs"), "pub struct Cache;\n").unwrap();

        std::fs::create_dir_all(dir.path().join("b/src")).unwrap();
        std::fs::write(
            dir.path().join("b/Cargo.toml"),
            "[package]\nname = \"b\"\nversion = \"0.1.0\"\n\n[[bin]]\nname = \"b\"\n",
        )
        .unwrap();
        std::fs::write(
            dir.path().join("b/src/main.rs"),
            "use a::Cache as CacheImpl; fn main() { let _ = CacheImpl; }\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[workspace]\nmembers = [\"b\", \"a\"]\n",
        )
        .unwrap();

        let metadata = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path())
            .exec()
            .unwrap();
        let mut crates = Vec::new();
        for pkg in &metadata.packages {
            crates.push((pkg.name.as_str().to_string(), parse_package(pkg).unwrap()));
        }

        let info = analyze_workspace_details(&crates);
        assert_eq!(info["b"].metrics.ce, 1);
        assert_eq!(info["a"].metrics.ca, 1);
        assert_eq!(info["b"].external_depends_on["main"]["a"], ["Cache"]);
    }

    #[test]
    fn bin_target_dependency() {
        use cargo_metadata::MetadataCommand;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("dep/src")).unwrap();
        std::fs::write(
            dir.path().join("dep/Cargo.toml"),
            "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("dep/src/lib.rs"), "pub struct Dep;\n").unwrap();

        std::fs::create_dir_all(dir.path().join("app/src/bin")).unwrap();
        std::fs::write(
            dir.path().join("app/Cargo.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = { path = \"../dep\" }\n\n[[bin]]\nname = \"cli\"\npath = \"src/bin/cli.rs\"\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("app/src/lib.rs"), "pub struct App;\n").unwrap();
        std::fs::write(
            dir.path().join("app/src/bin/cli.rs"),
            "use dep::Dep; fn main() { let _ = Dep; }\n",
        )
        .unwrap();

        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[workspace]\nmembers = [\"app\", \"dep\"]\n",
        )
        .unwrap();

        let metadata = MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path())
            .exec()
            .unwrap();
        let mut crates = Vec::new();
        for pkg in &metadata.packages {
            crates.push((pkg.name.as_str().to_string(), parse_package(pkg).unwrap()));
        }

        let info = analyze_workspace_details(&crates);
        assert_eq!(info["app"].metrics.ce, 1);
        assert_eq!(info["dep"].metrics.ca, 1);
        assert_eq!(info["app"].external_depends_on["main"]["dep"], ["Dep"]);
    }

    #[test]
    fn detects_multiple_cycles() {
        let src_a = "use crate_b::B; pub struct A(B);";
        let src_b = "use crate_a::A; pub struct B(A);";
        let src_c = "use crate_d::D; pub struct C(D);";
        let src_d = "use crate_c::C; pub struct D(C);";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();
        let file_d: syn::File = syn::parse_str(src_d).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
            ("crate_c".to_string(), vec![file_c]),
            ("crate_d".to_string(), vec![file_d]),
        ];

        let info = analyze_workspace_details(&crates);
        let mut cycles = dependency_cycles(&info);
        cycles.sort_by(|a, b| a[0].cmp(&b[0]));
        assert_eq!(cycles.len(), 2);
        assert!(cycles[0].contains(&"crate_a".to_string()));
        assert!(cycles[0].contains(&"crate_b".to_string()));
        assert!(cycles[1].contains(&"crate_c".to_string()));
        assert!(cycles[1].contains(&"crate_d".to_string()));
    }

    #[test]
    fn detects_no_cycles() {
        let src_a = "use crate_b::B; pub struct A(B);";
        let src_b = "pub struct B;";
        let src_c = "use crate_b::B; pub struct C(B);";

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();
        let file_c: syn::File = syn::parse_str(src_c).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a]),
            ("crate_b".to_string(), vec![file_b]),
            ("crate_c".to_string(), vec![file_c]),
        ];

        let info = analyze_workspace_details(&crates);
        let cycles = dependency_cycles(&info);
        assert!(cycles.is_empty());
    }

    #[test]
    fn where_clause_dependency() {
        let src_a = "pub trait Foo {}";
        let src_b = r#"
            use crate_a::Foo;
            pub fn bar<T>(_: T)
            where
                T: Foo,
            {}
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
        assert_eq!(b_info.external_depends_on["bar"]["crate_a"], ["Foo"]);
    }

    #[test]
    fn macro_method_generic_dependency() {
        let src_a = "pub struct A<T, E>(T, std::marker::PhantomData<E>);";
        let src_b = r#"
            use crate_a::A;

            pub struct B(A<u8, u8>);

            macro_rules! impl_invoke {
                ($that:expr, $req:expr) => {
                    $that.invoke($req)
                };
            }

            impl B {
                fn invoke(&self, _req: ()) -> () {
                    ()
                }
            }

            fn get_foo(b: &B, req: ()) -> () {
                impl_invoke!(b, req)
            }
        "#;

        let file_a: syn::File = syn::parse_str(src_a).unwrap();
        let file_b: syn::File = syn::parse_str(src_b).unwrap();

        let crates = vec![
            ("crate_a".to_string(), vec![file_a.clone()]),
            ("crate_b".to_string(), vec![file_b.clone()]),
        ];

        let info = analyze_workspace_details(&crates);
        let a_info = info.get("crate_a").unwrap();
        let b_info = info.get("crate_b").unwrap();

        assert_eq!(b_info.metrics.ce, 1);
        assert_eq!(a_info.metrics.ca, 1);
    }
    #[test]
    fn syntax_summary_helpers_respect_module_and_test_attributes() {
        let src = r#"
            #[cfg(test)]
            mod tests {
                pub trait Duplicate {}
                pub use external::Hidden;
            }

            pub mod module {
                pub use external::{Item as Alias, self, nested::Inner};
                pub use external as renamed;
                pub use external::nested::*;
                pub use unrelated::Something;
                use external::Private as PrivateAlias;
                #[cfg(test)] pub use external::Test;
                pub trait Super {}
                pub trait Extended: module::Super + 'static {
                    fn opaque(&self) -> impl Super;
                    fn boxed(&self) -> Box<dyn Super + 'static>;
                    fn nothing(&self);
                    #[cfg(test)] fn test(&self) -> Test;
                }
                pub struct Item;
                impl Item {
                    #[cfg(test)] fn internal() -> Test { todo!() }
                    fn make<'a>() -> Result<(&'a Self), ()> { todo!() }
                    fn raw() -> *const module::Item { todo!() }
                    fn primitive(&self) -> i32 { 0 }
                    fn tuple(&self) -> (Item, Item) { todo!() }
                    const NUMBER: u8 = 4;
                }
            }
        "#;
        let files = [
            syn::parse_str(src).unwrap(),
            syn::parse_str("#![cfg(test)] pub trait Ignored { fn test() -> u8; }").unwrap(),
        ];
        let methods = collect_methods(&files);
        let return_type =
            |owner: &str, method: &str| methods[&(owner.to_owned(), method.to_owned())].as_str();
        assert_eq!(methods.len(), 5);
        assert_eq!(return_type("Item", "make"), "Item");
        assert_eq!(return_type("Item", "raw"), "Item");
        assert_eq!(return_type("Item", "primitive"), "i32");
        assert_eq!(return_type("Extended", "opaque"), "Super");
        assert_eq!(return_type("Extended", "boxed"), "Super");
        let bounds = collect_trait_bounds(&files);
        assert_eq!(bounds.len(), 2);
        assert_eq!(bounds["Extended"], ["Super"]);
        let reexports = collect_reexports(&files, &HashSet::from(["external".to_string()]));
        assert_eq!(reexports.len(), 4);
        for (alias, name) in [
            ("Alias", "Item"),
            ("Inner", "Inner"),
            ("external", "external"),
            ("renamed", "external"),
        ] {
            assert_eq!(reexports[alias], ("external".to_string(), name.to_string()));
        }
    }

    #[test]
    fn standalone_entry_points_share_deduplication_and_resolve_package_targets() {
        let dir = tempfile::tempdir().unwrap();
        let source = dir.path().join("src");
        std::fs::create_dir(&source).unwrap();
        std::fs::write(
            dir.path().join("Cargo.toml"),
            "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [features]\ndefault = [\"selected\"]\nselected = []\n",
        )
        .unwrap();
        std::fs::write(
            source.join("lib.rs"),
            r#"
            pub struct Local;
            #[cfg(feature = "selected")]
            pub struct Selected(pub Local);
            #[cfg_attr(feature = "selected", cfg(test))]
            pub struct Hidden;
            "#,
        )
        .unwrap();
        std::fs::write(
            source.join("main.rs"),
            "pub struct Local; pub struct Use(pub Local, pub Local, pub pkg::Local); fn main() {}",
        )
        .unwrap();
        let metadata = cargo_metadata::MetadataCommand::new()
            .no_deps()
            .current_dir(dir.path())
            .exec()
            .unwrap();
        let package = &metadata.packages[0];
        let metrics = analyze_package(package, &HashSet::new()).unwrap();
        assert_eq!((metrics.n, metrics.r, metrics.ca, metrics.ce), (5, 3, 0, 0));
        let workspace =
            analyze_cargo_packages(&metadata, &[package], &EvaluationThresholds::default())
                .unwrap();
        assert_eq!(
            serde_json::to_value(&metrics).unwrap(),
            serde_json::to_value(&workspace[0].detail.metrics).unwrap()
        );

        let files = vec![syn::parse_str("pub struct T; pub struct U(pub T, pub T);").unwrap()];
        let standalone = analyze_files(&files, &HashSet::new());
        let workspace = analyze_workspace(&[("pkg".to_string(), files)]);
        assert_eq!(standalone.r, 1);
        assert_eq!(standalone.r, workspace["pkg"].r);

        let files = [syn::parse_str("pub struct U(pub T, pub T);").unwrap()];
        let metrics = analyze_files(&files, &HashSet::from(["T".to_string()]));
        assert_eq!((metrics.n, metrics.r, metrics.ca, metrics.ce), (1, 0, 0, 1));
    }

    #[test]
    fn resolves_imports_scoped_to_blocks_and_exported_crate_aliases() {
        let files = [
            (
                "lib",
                r#"
                pub mod model {
                    pub struct First;
                    pub struct Second;
                    pub(crate) struct Private;
                }
                pub use model::*;
            "#,
            ),
            (
                "consumer",
                r#"
                extern crate lib as upstream;
                mod sibling {
                    pub struct Alias;
                    pub type Sibling = Alias;
                }
                pub struct Owner;
                impl Owner {
                    fn apply() {
                        use upstream::{self as full, First as Alias};
                        let _: Option<Late> = None;
                        let _: Option<Alias> = None;
                        use full::Second as Late;
                    }
                    fn separate() -> self::sibling::Sibling { todo!() }
                }
            "#,
            ),
        ];
        let crates: Vec<_> = files
            .into_iter()
            .map(|(name, text)| (name.to_string(), vec![syn::parse_str(text).unwrap()]))
            .collect();
        let report = analyze_workspace_details(&crates);
        let consumer = &report["consumer"];
        assert_eq!(consumer.metrics.ce, 1);
        assert_eq!(
            consumer.external_depends_on["Owner"]["lib"],
            ["First", "Second"]
        );
        assert_eq!(consumer.internal_depends_on["Owner"], ["Sibling"]);
        assert_eq!(consumer.internal_depends_on["Sibling"], ["Alias"]);
    }

    #[test]
    fn infers_method_receivers_without_mixing_same_named_types() {
        let files = [
            (
                "upstream",
                r#"
                pub mod provided {
                    pub struct Builder;
                    pub struct Final;
                    impl Builder {
                        pub fn finish(&self) -> Final { Final }
                    }
                    impl Final { pub fn complete(&self) {} }
                }
            "#,
            ),
            (
                "app",
                r#"
                use upstream::provided::Builder;
                pub struct Owner;
                impl Owner {
                    fn run(builder: &Builder) {
                        let selected = (&builder).finish();
                        selected.complete();
                    }
                }
                pub mod unrelated {
                    pub struct Builder;
                    pub struct Another;
                    impl Builder {
                        pub fn finish(&self) -> Another { Another }
                    }
                }
            "#,
            ),
        ];
        let crates: Vec<_> = files
            .into_iter()
            .map(|(name, text)| (name.to_string(), vec![syn::parse_str(text).unwrap()]))
            .collect();
        let report = analyze_workspace_details(&crates);
        assert_eq!(
            report["app"].external_depends_on["Owner"]["upstream"],
            ["Builder", "Final"]
        );
        assert_eq!(report["app"].internal_depends_on["Builder"], ["Another"]);
    }
}
