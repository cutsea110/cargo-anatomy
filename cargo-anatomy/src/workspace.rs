use crate::analysis::{analyze, CrateInput, TargetInput};
use crate::source::{
    default_features, enable_features, is_library, parse_targets, primary_target, Cfg, Host,
};
use crate::{CrateDetail, CrateKind, DiagramDetails, EvaluationThresholds, SymbolModules};
use cargo_metadata::{Dependency, DependencyKind, Metadata, Node, Package, PackageId, Resolve};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

/// A package's analysis and the names used in CLI output.
pub struct PackageAnalysis {
    /// Package name, with version information when necessary to distinguish packages.
    pub package_name: String,
    /// Rust crate name of the primary Cargo target.
    pub crate_name: String,
    /// Unique name used in dependency maps and diagrams.
    pub graph_name: String,
    /// Metrics and dependency details.
    pub detail: CrateDetail,
}

/// Analyze selected Cargo packages using their own target roots and dependency names.
pub fn analyze_cargo_packages(
    metadata: &Metadata,
    packages: &[&Package],
    thresholds: &EvaluationThresholds,
) -> Result<Vec<PackageAnalysis>, Box<dyn std::error::Error>> {
    analyze_cargo_packages_for_host(metadata, packages, thresholds, &Host::detect())
}

/// Analyze selected Cargo packages with the given compiler host and cfg values.
pub fn analyze_cargo_packages_for_host(
    metadata: &Metadata,
    packages: &[&Package],
    thresholds: &EvaluationThresholds,
    host: &Host,
) -> Result<Vec<PackageAnalysis>, Box<dyn std::error::Error>> {
    Ok(
        analyze_cargo_packages_for_diagram(metadata, packages, thresholds, host, false)?
            .into_iter()
            .map(|(analysis, _)| analysis)
            .collect(),
    )
}

/// Analyze Cargo packages and optionally collect their symbols' module paths.
#[doc(hidden)]
pub fn analyze_cargo_packages_for_host_with_modules(
    metadata: &Metadata,
    packages: &[&Package],
    thresholds: &EvaluationThresholds,
    host: &Host,
    include_modules: bool,
) -> Result<Vec<(PackageAnalysis, SymbolModules)>, Box<dyn std::error::Error>> {
    Ok(
        analyze_cargo_packages_for_diagram(metadata, packages, thresholds, host, include_modules)?
            .into_iter()
            .map(|(analysis, diagram)| (analysis, diagram.modules))
            .collect(),
    )
}

/// Analyze Cargo packages and optionally collect source details for expanded diagrams.
#[doc(hidden)]
pub fn analyze_cargo_packages_for_diagram(
    metadata: &Metadata,
    packages: &[&Package],
    thresholds: &EvaluationThresholds,
    host: &Host,
    include_diagram_details: bool,
) -> Result<Vec<(PackageAnalysis, DiagramDetails)>, Box<dyn std::error::Error>> {
    let packages = unique_packages(packages);
    let package_indices: HashMap<_, _> = packages
        .iter()
        .enumerate()
        .map(|(index, package)| (&package.id, index))
        .collect();
    let workspace: HashSet<_> = metadata.workspace_members.iter().collect();
    let resolved: HashMap<_, _> = metadata
        .resolve
        .iter()
        .flat_map(|resolve| &resolve.nodes)
        .map(|node| (&node.id, node))
        .collect();

    let manifests = ManifestGraph::new(&packages, host);
    let mut features = manifests.features(&packages);
    for (package, features) in packages.iter().zip(&mut features) {
        if let Some(node) = resolved.get(&package.id) {
            *features = node.features.iter().map(ToString::to_string).collect();
        }
    }
    let names = package_names(&packages);
    let parsed: Vec<_> = packages
        .iter()
        .zip(&features)
        .map(|(package, features)| {
            parse_targets(
                package,
                &Cfg {
                    features: Some(features.clone()),
                    host: Some(host),
                },
            )
        })
        .collect::<Result<_, _>>()?;

    let inputs: Vec<_> = packages
        .iter()
        .zip(&parsed)
        .enumerate()
        .map(|(index, (package, targets))| CrateInput {
            name: names[index].graph.clone(),
            kind: if workspace.contains(&package.id) {
                CrateKind::Workspace
            } else {
                CrateKind::External
            },
            targets: targets
                .iter()
                .map(|(target, file)| TargetInput {
                    name: target.name.clone(),
                    files: vec![file],
                })
                .collect(),
            library: targets.iter().position(|(target, _)| is_library(target)),
            dependencies: if let Some(node) = resolved.get(&package.id) {
                resolved_dependencies(node, &package_indices, host)
            } else {
                manifests.dependencies(index, &packages, &features[index])
            },
            anyhow_aliases: anyhow_aliases(package, &features[index], host),
        })
        .collect();

    let mut diagrams = vec![DiagramDetails::default(); packages.len()];
    let details = analyze(
        &inputs,
        thresholds,
        &HashSet::new(),
        Some(host),
        include_diagram_details.then_some(&mut diagrams),
    );
    Ok(names
        .into_iter()
        .zip(details)
        .zip(diagrams)
        .map(|((names, detail), diagram)| {
            let analysis = PackageAnalysis {
                package_name: names.package,
                crate_name: names.krate,
                graph_name: names.graph,
                detail,
            };
            (analysis, diagram)
        })
        .collect())
}

/// Direct, host-active normal Cargo dependencies between the selected packages.
///
/// The keys and values use the same graph names as the analysis dependency maps.
pub fn cargo_dependency_graph(
    resolve: &Resolve,
    packages: &[&Package],
    host: &Host,
) -> BTreeMap<String, BTreeSet<String>> {
    let packages = unique_packages(packages);
    let names: HashMap<_, _> = packages
        .iter()
        .zip(package_names(&packages))
        .map(|(package, names)| (&package.id, names.graph))
        .collect();
    let mut graph = BTreeMap::new();
    for node in &resolve.nodes {
        let Some(source) = names.get(&node.id) else {
            continue;
        };
        let destinations: BTreeSet<_> = node
            .deps
            .iter()
            .filter(|dep| host.includes_normal_dependency(dep))
            .filter_map(|dep| names.get(&dep.pkg).cloned())
            .collect();
        if !destinations.is_empty() {
            graph.insert(source.clone(), destinations);
        }
    }
    graph
}

fn unique_packages<'a>(packages: &[&'a Package]) -> Vec<&'a Package> {
    let mut packages = packages.to_vec();
    packages.sort_by_key(|package| &package.id.repr);
    packages.dedup_by_key(|package| &package.id);
    packages
}

fn resolved_dependencies(
    node: &Node,
    packages: &HashMap<&PackageId, usize>,
    host: &Host,
) -> HashMap<String, usize> {
    let dependencies = node
        .deps
        .iter()
        .filter(|dep| host.includes_normal_dependency(dep))
        .filter_map(|dep| Some((dep.name.clone(), *packages.get(&dep.pkg)?)));
    unambiguous_dependencies(dependencies)
}

type PathDependencies<'a> = Vec<Vec<(&'a Dependency, usize)>>;

struct ManifestGraph<'a>(PathDependencies<'a>);

impl<'a> ManifestGraph<'a> {
    fn new(packages: &[&'a Package], host: &Host) -> Self {
        let path_to_package: HashMap<_, _> = packages
            .iter()
            .enumerate()
            .filter_map(|(index, package)| Some((package.manifest_path.parent()?, index)))
            .collect();
        Self(
            packages
                .iter()
                .map(|package| {
                    package
                        .dependencies
                        .iter()
                        .filter(|dep| {
                            dep.kind == DependencyKind::Normal
                                && dep
                                    .target
                                    .as_ref()
                                    .is_none_or(|platform| host.matches(&platform.to_string()))
                        })
                        .filter_map(|dep| {
                            let index = *path_to_package.get(dep.path.as_deref()?)?;
                            let target = packages[index];
                            (dep.name == target.name.as_str() && dep.req.matches(&target.version))
                                .then_some((dep, index))
                        })
                        .collect()
                })
                .collect(),
        )
    }

    fn features(&self, packages: &[&Package]) -> Vec<HashSet<String>> {
        let mut features: Vec<_> = packages.iter().map(|pkg| default_features(pkg)).collect();
        loop {
            let mut changed = false;
            for (index, deps) in self.0.iter().enumerate() {
                for &(dependency, target) in deps {
                    let key = dependency.rename.as_deref().unwrap_or(&dependency.name);
                    let links: Vec<_> = features[index]
                        .iter()
                        .filter_map(|feature| packages[index].features.get(feature))
                        .flatten()
                        .filter_map(|feature| feature.split_once('/'))
                        .filter(|(dep, _)| dep.trim_end_matches('?') == key)
                        .map(|(_, feature)| feature)
                        .collect();
                    if !dependency_enabled(packages[index], dependency, &features[index]) {
                        continue;
                    }
                    let old = features[target].len();
                    if dependency.uses_default_features {
                        enable_features(packages[target], &mut features[target], ["default"]);
                    }
                    enable_features(
                        packages[target],
                        &mut features[target],
                        dependency.features.iter().map(String::as_str).chain(links),
                    );
                    changed |= features[target].len() != old;
                }
            }
            if !changed {
                return features;
            }
        }
    }

    fn dependencies(
        &self,
        index: usize,
        packages: &[&Package],
        features: &HashSet<String>,
    ) -> HashMap<String, usize> {
        unambiguous_dependencies(self.0[index].iter().filter_map(|&(dep, target)| {
            if !dependency_enabled(packages[index], dep, features) {
                return None;
            }
            let name = if let Some(alias) = &dep.rename {
                alias.replace('-', "_")
            } else {
                primary_target(packages[target])?.name.clone()
            };
            Some((name, target))
        }))
    }
}

fn dependency_enabled(
    package: &Package,
    dependency: &Dependency,
    features: &HashSet<String>,
) -> bool {
    if !dependency.optional {
        return true;
    }
    let name = dependency.rename.as_deref().unwrap_or(&dependency.name);
    features.contains(name)
        || features
            .iter()
            .filter_map(|feature| package.features.get(feature))
            .flatten()
            .any(|feature| {
                feature.strip_prefix("dep:") == Some(name)
                    || feature.split_once('/').is_some_and(|(dep, _)| dep == name)
            })
}

pub(crate) fn anyhow_aliases(
    package: &Package,
    features: &HashSet<String>,
    host: &Host,
) -> Vec<String> {
    package
        .dependencies
        .iter()
        .filter(|dep| {
            dep.name == "anyhow"
                && dep.kind == DependencyKind::Normal
                && dep
                    .target
                    .as_ref()
                    .is_none_or(|platform| host.matches(&platform.to_string()))
                && dependency_enabled(package, dep, features)
        })
        .map(|dep| dep.rename.as_deref().unwrap_or("anyhow").replace('-', "_"))
        .collect()
}

fn unambiguous_dependencies(
    dependencies: impl IntoIterator<Item = (String, usize)>,
) -> HashMap<String, usize> {
    let mut aliases = HashMap::<_, Option<_>>::new();
    for (name, package) in dependencies {
        aliases
            .entry(name)
            .and_modify(|existing| {
                if *existing != Some(package) {
                    *existing = None;
                }
            })
            .or_insert(Some(package));
    }
    aliases
        .into_iter()
        .filter_map(|(name, package)| Some((name, package?)))
        .collect()
}

struct Names {
    package: String,
    krate: String,
    graph: String,
}

/// Rust crate name of the package's primary library or binary target.
pub fn crate_target_name(package: &Package) -> String {
    primary_target(package).map_or_else(
        || package.name.replace('-', "_"),
        |target| target.name.clone(),
    )
}

fn package_names(packages: &[&Package]) -> Vec<Names> {
    let crate_names: Vec<_> = packages.iter().map(|pkg| crate_target_name(pkg)).collect();
    let mut same_package = HashMap::new();
    let mut same_version = HashMap::new();
    let mut same_crate = HashMap::new();
    for (pkg, name) in packages.iter().zip(&crate_names) {
        *same_package.entry(pkg.name.as_str()).or_insert(0) += 1;
        *same_version
            .entry((pkg.name.as_str(), &pkg.version))
            .or_insert(0) += 1;
        *same_crate.entry(name.as_str()).or_insert(0) += 1;
    }
    let mut source_index = HashMap::new();
    packages
        .iter()
        .zip(&crate_names)
        .map(|(pkg, name)| {
            let package_name = pkg.name.as_str();
            let package = if same_package[package_name] == 1 {
                package_name.to_string()
            } else if same_version[&(package_name, &pkg.version)] == 1 {
                format!("{package_name}@{}", pkg.version)
            } else {
                let counter = source_index
                    .entry((package_name, &pkg.version))
                    .or_insert(0);
                *counter += 1;
                format!("{package_name}@{}#{counter}", pkg.version)
            };
            let graph = if same_crate[name.as_str()] == 1 {
                name.clone()
            } else {
                format!("{name}@{package}")
            };
            Names {
                package,
                krate: name.clone(),
                graph,
            }
        })
        .collect()
}
