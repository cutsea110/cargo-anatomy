use crate::{CrateDetails, OutputEntry};
use cargo_anatomy::ClassKind;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::fmt::Write;

#[derive(Clone, Copy)]
pub(crate) enum Format {
    Dot,
    Mermaid,
}

pub(crate) enum Graph<'a> {
    Types,
    Cargo(&'a BTreeMap<String, BTreeSet<String>>),
    Symbols,
}

pub(crate) struct Options<'a> {
    pub(crate) graph: Graph<'a>,
    pub(crate) expanded: &'a HashSet<String>,
    pub(crate) external_scopes: Option<&'a [String]>,
}

struct Node<'a> {
    id: String,
    entry: &'a OutputEntry,
    symbols: BTreeMap<&'a str, String>,
    expanded: bool,
    classes: HashSet<&'a str>,
}

impl<'a> Node<'a> {
    fn new(entry: &'a OutputEntry, id: String, expanded: bool, ids: &mut HashSet<String>) -> Self {
        let mut symbols = BTreeMap::new();
        let mut classes = HashSet::new();
        if let Some(details) = &entry.details {
            classes.extend(
                details
                    .classes
                    .iter()
                    .filter(|class| !matches!(class.kind, ClassKind::Macro))
                    .map(|class| class.name.as_str()),
            );
            if expanded {
                for name in symbol_names(details) {
                    let symbol_id = allocate_id(&format!("{id}_{name}"), ids);
                    symbols.insert(name, symbol_id);
                }
            }
        }
        Self {
            id,
            entry,
            symbols,
            expanded,
            classes,
        }
    }

    fn symbol(&self, name: &str) -> &str {
        if self.expanded {
            &self.symbols[name]
        } else {
            &self.id
        }
    }

    fn label(&self, newline: &str) -> String {
        let m = &self.entry.metrics;
        let e = &self.entry.evaluation;
        format!(
            "{}{newline}n={} r={} h={:.2}{newline}ca={} ce={} a={:.2} i={:.2} d'={:.2}{newline}A={:?} H={:?} I={:?} D'={:?}",
            self.entry.crate_name, m.n, m.r, m.h, m.ca, m.ce, m.a, m.i, m.d_prime, e.a, e.h, e.i, e.d_prime,
        )
    }

    fn draw(&self, out: &mut String, format: Format) {
        let id = &self.id;
        match format {
            Format::Dot if self.expanded => {
                writeln!(out, "    subgraph cluster_{id} {{").unwrap();
                writeln!(out, "        label=\"{}\";", self.label("\\n")).unwrap();
                for (name, id) in &self.symbols {
                    writeln!(out, "        \"{id}\" [label=\"{name}\"];").unwrap();
                }
                writeln!(out, "    }}").unwrap();
            }
            Format::Dot => {
                writeln!(out, "    \"{id}\" [label=\"{}\"];", self.label("\\n")).unwrap();
            }
            Format::Mermaid if self.expanded => {
                writeln!(out, "    subgraph {id}[\"{}\"]", self.label("<br/>")).unwrap();
                for (name, id) in &self.symbols {
                    writeln!(out, "        {id}[\"{name}\"]").unwrap();
                }
                writeln!(out, "    end").unwrap();
            }
            Format::Mermaid => {
                writeln!(out, "    {id}[\"{}\"]", self.label("<br/>")).unwrap();
            }
        }
    }
}

fn symbol_names(details: &CrateDetails) -> BTreeSet<&str> {
    details
        .classes
        .iter()
        .map(|class| class.name.as_str())
        .chain(details.internal_depends_on.keys().map(String::as_str))
        .chain(details.internal_depended_by.keys().map(String::as_str))
        .chain(details.external_depends_on.keys().map(String::as_str))
        .chain(details.external_depended_by.keys().map(String::as_str))
        .collect()
}

fn allocate_id(name: &str, used: &mut HashSet<String>) -> String {
    let normalized: String = name
        .chars()
        .map(|ch| if ch.is_ascii_alphanumeric() { ch } else { '_' })
        .collect();
    let base = if normalized == "end" || normalized.starts_with(|ch: char| ch.is_ascii_digit()) {
        format!("node_{normalized}")
    } else {
        normalized
    };
    let mut id = base.clone();
    let mut suffix = 1;
    while !used.insert(id.clone()) {
        suffix += 1;
        id = format!("{base}_{suffix}");
    }
    id
}

pub(crate) fn render(
    entries: &[OutputEntry],
    names: &[(String, String)],
    options: &Options<'_>,
    format: Format,
) -> String {
    let mut out = match format {
        Format::Dot => {
            "digraph cargo_anatomy {\n    rankdir=LR;\n    node [shape=box];\n".to_string()
        }
        Format::Mermaid => "graph LR\n".to_string(),
    };
    let graph_label = match options.graph {
        Graph::Types => None,
        Graph::Cargo(_) => Some("cargo"),
        Graph::Symbols => Some("symbols"),
    };
    if let Some(graph) = graph_label {
        let comment = match format {
            Format::Dot => "//",
            Format::Mermaid => "%%",
        };
        let scope = match options.external_scopes {
            None => "workspace".to_string(),
            Some([]) => "workspace and direct external dependencies".to_string(),
            Some(scopes) => {
                format!("workspace and direct external dependencies matching {scopes:?}")
            }
        };
        writeln!(
            out,
            "    {comment} graph={graph}; target=host {}/{}; scope={scope}; test_targets=false",
            std::env::consts::OS,
            std::env::consts::ARCH,
        )
        .unwrap();
    }
    let mut used = HashSet::new();
    let ids: Vec<_> = names
        .iter()
        .map(|(name, _)| allocate_id(name, &mut used))
        .collect();
    let nodes: Vec<_> = entries
        .iter()
        .zip(names)
        .zip(ids)
        .map(|((entry, (name, _)), id)| {
            Node::new(
                entry,
                id,
                options.expanded.contains(name) && entry.details.is_some(),
                &mut used,
            )
        })
        .collect();
    let by_name: HashMap<_, _> = names
        .iter()
        .map(|(name, _)| name.as_str())
        .zip(&nodes)
        .collect();

    for node in &nodes {
        node.draw(&mut out, format);
    }
    match options.graph {
        Graph::Cargo(dependencies) => {
            for (source, destinations) in dependencies {
                draw_cargo_edges(
                    &mut out,
                    by_name[source.as_str()],
                    destinations,
                    &by_name,
                    format,
                );
            }
        }
        Graph::Types | Graph::Symbols => {
            let count_symbols = matches!(options.graph, Graph::Symbols);
            for node in &nodes {
                draw_source_edges(&mut out, node, &by_name, format, count_symbols);
            }
        }
    }
    if matches!(format, Format::Dot) {
        out.push_str("}\n");
    }
    out
}

fn draw_cargo_edges(
    out: &mut String,
    node: &Node<'_>,
    destinations: &BTreeSet<String>,
    nodes: &HashMap<&str, &Node<'_>>,
    format: Format,
) {
    let details = node
        .entry
        .details
        .as_ref()
        .expect("Cargo view has source details");
    let used_packages: HashSet<_> = details
        .external_depends_on
        .values()
        .flat_map(|packages| packages.keys())
        .collect();
    for destination in destinations {
        let label = if used_packages.contains(destination) {
            "1"
        } else {
            "1 (no use detected)"
        };
        draw_edge(
            out,
            &node.id,
            &nodes[destination.as_str()].id,
            Some(label),
            format,
        );
    }
}

fn draw_source_edges(
    out: &mut String,
    node: &Node<'_>,
    nodes: &HashMap<&str, &Node<'_>>,
    format: Format,
    count_symbols: bool,
) {
    let Some(details) = &node.entry.details else {
        return;
    };
    if node.expanded {
        for (source, targets) in &details.internal_depends_on {
            for target in targets {
                draw_edge(out, node.symbol(source), node.symbol(target), None, format);
            }
        }
    }

    let mut individual = BTreeSet::new();
    let mut packages = BTreeMap::<&str, usize>::new();
    for (source, dependencies) in &details.external_depends_on {
        for (destination, targets) in dependencies {
            let Some(target_node) = nodes.get(destination.as_str()) else {
                continue;
            };
            if node.expanded || target_node.expanded {
                for target in targets {
                    individual.insert((node.symbol(source), target_node.symbol(target)));
                }
            } else {
                let count = packages.entry(&target_node.id).or_default();
                if count_symbols
                    || (node.classes.contains(source.as_str())
                        && targets
                            .iter()
                            .any(|target| target_node.classes.contains(target.as_str())))
                {
                    *count += 1;
                }
            }
        }
    }
    for (source, target) in individual {
        draw_edge(out, source, target, None, format);
    }
    for (target, count) in packages {
        if matches!(format, Format::Mermaid) && !count_symbols {
            // Preserve the output of the original type diagram.
            writeln!(out, "    {} --|{count}|--> {target}", node.id).unwrap();
        } else {
            draw_edge(out, &node.id, target, Some(&count.to_string()), format);
        }
    }
}

fn draw_edge(out: &mut String, src: &str, dst: &str, label: Option<&str>, format: Format) {
    match (format, label) {
        (Format::Dot, Some(label)) => {
            writeln!(out, "    \"{src}\" -> \"{dst}\" [taillabel=\"{label}\"];")
        }
        (Format::Dot, None) => writeln!(out, "    \"{src}\" -> \"{dst}\";"),
        (Format::Mermaid, Some(label)) => writeln!(out, "    {src} -->|\"{label}\"| {dst}"),
        (Format::Mermaid, None) => writeln!(out, "    {src} --> {dst}"),
    }
    .unwrap();
}
