use crate::{layout, CrateDetails, OutputEntry};
use cargo_anatomy::{AbstractionMeasure, ClassKind, DiagramDetails, SymbolModules};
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
    pub(crate) diagrams: &'a HashMap<String, DiagramDetails>,
    /// Packages to centre the diagram on. When not empty, only these packages,
    /// their direct neighbours and the edges that touch them are drawn.
    pub(crate) focus: &'a HashSet<String>,
    pub(crate) external_scopes: Option<&'a [String]>,
    pub(crate) host: &'a str,
    /// The measure of abstraction the node labels show beside `d'`.
    pub(crate) abstraction: AbstractionMeasure,
}

struct Node<'a> {
    id: String,
    entry: &'a OutputEntry,
    symbols: BTreeMap<&'a str, String>,
    module_paths: Option<&'a SymbolModules>,
    focused: bool,
    classes: HashSet<&'a str>,
    abstraction: AbstractionMeasure,
}

impl<'a> Node<'a> {
    fn new(
        entry: &'a OutputEntry,
        id: String,
        module_paths: Option<&'a SymbolModules>,
        focused: bool,
        abstraction: AbstractionMeasure,
        ids: &mut HashSet<String>,
    ) -> Self {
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
            if module_paths.is_some() {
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
            module_paths: module_paths.filter(|_| entry.details.is_some()),
            focused,
            classes,
            abstraction,
        }
    }

    fn expanded(&self) -> bool {
        self.module_paths.is_some()
    }

    fn symbol(&self, name: &str) -> &str {
        if self.expanded() {
            &self.symbols[name]
        } else {
            &self.id
        }
    }

    fn label(&self, newline: &str) -> String {
        let m = &self.entry.metrics;
        let e = &self.entry.evaluation;
        // The value d' and the evaluations are worked out from, under its own name.
        let (a, symbol) = match self.abstraction {
            AbstractionMeasure::A => ("a", "A"),
            AbstractionMeasure::AEffective => ("a_effective", "A_effective"),
        };
        format!(
            "{}{newline}n={} r={} h={:.2}{newline}ca={} ce={} {a}={:.2} i={:.2} d'={:.2}{newline}{symbol}={:?} H={:?} I={:?} D'={:?}",
            self.entry.crate_name, m.n, m.r, m.h, m.ca, m.ce, m.abstraction(self.abstraction), m.i, m.d_prime, e.a, e.h, e.i, e.d_prime,
        )
    }

    /// The identifiers this node draws: its symbols when expanded, else itself.
    fn leaves(&self) -> Vec<&str> {
        if self.expanded() {
            self.symbols.values().map(String::as_str).collect()
        } else {
            vec![&self.id]
        }
    }

    fn draw(
        &self,
        out: &mut String,
        format: Format,
        order: &Order<'_>,
        used: &mut HashSet<String>,
    ) {
        let id = &self.id;
        match format {
            Format::Dot if self.expanded() => {
                writeln!(out, "    subgraph cluster_{id} {{").unwrap();
                writeln!(out, "        label=\"{}\";", self.label("\\n")).unwrap();
                if self.focused {
                    writeln!(out, "        penwidth=3;").unwrap();
                }
            }
            Format::Dot => {
                let style = if self.focused { ", penwidth=3" } else { "" };
                writeln!(
                    out,
                    "    \"{id}\" [label=\"{}\"{style}];",
                    self.label("\\n")
                )
                .unwrap();
            }
            Format::Mermaid if self.expanded() => {
                writeln!(out, "    subgraph {id}[\"{}\"]", self.label("<br/>")).unwrap();
            }
            Format::Mermaid => {
                writeln!(out, "    {id}[\"{}\"]", self.label("<br/>")).unwrap();
            }
        }
        if let Some(module_paths) = self.module_paths {
            let mut symbols: Vec<_> = self.symbols.iter().collect();
            symbols.sort_by_key(|(_, id)| order.place(id));
            let mut root = Module::default();
            for (position, (&name, id)) in symbols.into_iter().enumerate() {
                let path = module_paths.get(name).map_or(&[][..], Vec::as_slice);
                let mut module = &mut root;
                for component in path {
                    module = module.children.entry(component).or_insert_with(|| Module {
                        position,
                        ..Module::default()
                    });
                }
                module.symbols.push((name, id));
            }
            root.draw(out, format, id, 8, used);
            close_subgraph(out, format, 4);
        }
        if self.focused && matches!(format, Format::Mermaid) {
            writeln!(out, "    style {id} stroke-width:4px").unwrap();
        }
    }
}

#[derive(Default)]
struct Module<'a> {
    /// Position of the first symbol belonging to this module or its children.
    position: usize,
    symbols: Vec<(&'a str, &'a str)>,
    children: BTreeMap<&'a str, Module<'a>>,
}

impl Module<'_> {
    fn draw(
        &self,
        out: &mut String,
        format: Format,
        parent: &str,
        indent: usize,
        used: &mut HashSet<String>,
    ) {
        for (name, id) in &self.symbols {
            match format {
                Format::Dot => writeln!(out, "{:indent$}\"{id}\" [label=\"{name}\"];", ""),
                Format::Mermaid => writeln!(out, "{:indent$}{id}[\"{name}\"]", ""),
            }
            .unwrap();
        }
        let mut children: Vec<_> = self.children.iter().collect();
        children.sort_by_key(|(_, module)| module.position);
        for (name, module) in children {
            let id = allocate_id(&format!("{parent}_module_{name}"), used);
            match format {
                Format::Dot => {
                    writeln!(out, "{:indent$}subgraph cluster_{id} {{", "").unwrap();
                    let attributes = indent + 4;
                    writeln!(out, "{:attributes$}label=\"{name}\";", "").unwrap();
                    // Nested clusters inherit the package's border width in DOT.
                    writeln!(out, "{:attributes$}penwidth=1;", "").unwrap();
                }
                Format::Mermaid => {
                    writeln!(out, "{:indent$}subgraph {id}[\"{name}\"]", "").unwrap()
                }
            }
            module.draw(out, format, &id, indent + 4, used);
            close_subgraph(out, format, indent);
        }
    }
}

fn close_subgraph(out: &mut String, format: Format, indent: usize) {
    let closing = match format {
        Format::Dot => "}",
        Format::Mermaid => "end",
    };
    writeln!(out, "{:indent$}{closing}", "").unwrap();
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
            "    {comment} graph={graph}; target=host {}; scope={scope}; test_targets=false",
            options.host,
        )
        .unwrap();
    }
    if !options.focus.is_empty() {
        let comment = match format {
            Format::Dot => "//",
            Format::Mermaid => "%%",
        };
        let focus: BTreeSet<_> = options.focus.iter().map(String::as_str).collect();
        let focus = focus.into_iter().collect::<Vec<_>>().join(",");
        writeln!(out, "    {comment} focus={focus}").unwrap();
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
                options
                    .expanded
                    .contains(name)
                    .then(|| &options.diagrams[name].modules),
                options.focus.contains(name),
                options.abstraction,
                &mut used,
            )
        })
        .collect();
    let by_name: HashMap<_, _> = names
        .iter()
        .map(|(name, _)| name.as_str())
        .zip(&nodes)
        .collect();

    let mut edges = Vec::new();
    match options.graph {
        Graph::Cargo(dependencies) => {
            for (source, destinations) in dependencies {
                cargo_edges(&mut edges, by_name[source.as_str()], destinations, &by_name);
            }
        }
        Graph::Types | Graph::Symbols => {
            let count_symbols = matches!(options.graph, Graph::Symbols);
            for ((name, _), node) in names.iter().zip(&nodes) {
                source_edges(
                    &mut edges,
                    name,
                    node,
                    &by_name,
                    options.diagrams.get(name),
                    count_symbols,
                );
            }
        }
    }

    // Renderers start their own crossing reduction from the order in which nodes
    // and edges are written, so write them in an order that already has few
    // crossings. Identifiers were allocated above and do not depend on it.
    let drawn = focus_on(&nodes, &mut edges, !options.focus.is_empty());
    let order = Order::new(&drawn, &edges);
    let mut ordered = drawn.clone();
    ordered.sort_by_key(|node| node.leaves().into_iter().map(|id| order.place(id)).min());
    edges.sort_by_key(|edge| {
        let [rank, position, symbol_rank, symbol_position] = order.place(edge.target);
        (
            order.place(edge.source),
            [position, rank, symbol_position, symbol_rank],
        )
    });
    for node in ordered {
        node.draw(&mut out, format, &order, &mut used);
    }
    for edge in &edges {
        edge.draw(&mut out, format);
    }
    if matches!(format, Format::Dot) {
        out.push_str("}\n");
    }
    out
}

/// Narrows the diagram to the focused packages and their direct neighbours.
/// Edges between two different packages survive only when one of them is
/// focused, so neighbours are not connected to each other. Edges inside a
/// drawn package are kept. Without a focus everything is drawn.
fn focus_on<'a>(
    nodes: &'a [Node<'a>],
    edges: &mut Vec<Edge<'a>>,
    enabled: bool,
) -> Vec<&'a Node<'a>> {
    if !enabled {
        return nodes.iter().collect();
    }
    let owners: HashMap<_, _> = nodes
        .iter()
        .enumerate()
        .flat_map(|(package, node)| node.leaves().into_iter().map(move |id| (id, package)))
        .collect();
    let mut drawn: Vec<_> = nodes.iter().map(|node| node.focused).collect();
    edges.retain(|edge| {
        let (source, target) = (owners[edge.source], owners[edge.target]);
        let touches_focus = nodes[source].focused || nodes[target].focused;
        if touches_focus {
            drawn[source] = true;
            drawn[target] = true;
        }
        source == target || touches_focus
    });
    edges.retain(|edge| drawn[owners[edge.source]]);
    nodes
        .iter()
        .zip(drawn)
        .filter_map(|(node, drawn)| drawn.then_some(node))
        .collect()
}

/// Where the layered layout puts each drawn identifier: the rank and position
/// of its package among the packages, then its own rank and position among
/// the symbols of that package. Laying out packages first keeps the symbols
/// of an expanded package together, as its subgraph requires.
struct Order<'a>(HashMap<&'a str, [usize; 4]>);

impl<'a> Order<'a> {
    fn new(nodes: &[&'a Node<'a>], edges: &[Edge<'a>]) -> Self {
        // The package and the index within it of each identifier.
        let owners: HashMap<_, _> = nodes
            .iter()
            .copied()
            .enumerate()
            .flat_map(|(package, node)| {
                node.leaves()
                    .into_iter()
                    .enumerate()
                    .map(move |(index, id)| (id, (package, index)))
            })
            .collect();
        let mut between = BTreeSet::new();
        let mut within = vec![BTreeSet::new(); nodes.len()];
        for edge in edges {
            let (source, source_index) = owners[edge.source];
            let (target, target_index) = owners[edge.target];
            if source == target {
                within[source].insert((source_index, target_index));
            } else {
                between.insert((source, target));
            }
        }
        let packages = layout::place(nodes.len(), &between);
        let mut places = HashMap::new();
        for ((node, (rank, position)), within) in nodes.iter().copied().zip(packages).zip(within) {
            let leaves = node.leaves();
            let symbols = layout::place(leaves.len(), &within);
            for (id, (symbol_rank, symbol_position)) in leaves.into_iter().zip(symbols) {
                places.insert(id, [rank, position, symbol_rank, symbol_position]);
            }
        }
        Self(places)
    }

    fn place(&self, id: &str) -> [usize; 4] {
        self.0[id]
    }
}

enum Label {
    None,
    Text(String),
    /// The count of the original type diagram, whose Mermaid form is kept.
    TypeCount(usize),
    Implementation {
        also_referenced: bool,
    },
}

struct Edge<'a> {
    source: &'a str,
    target: &'a str,
    label: Label,
}

impl Edge<'_> {
    fn draw(&self, out: &mut String, format: Format) {
        let (source, target) = (self.source, self.target);
        match (format, &self.label) {
            (Format::Dot, Label::None) => writeln!(out, "    \"{source}\" -> \"{target}\";"),
            (Format::Dot, Label::Text(label)) => {
                writeln!(
                    out,
                    "    \"{source}\" -> \"{target}\" [taillabel=\"{label}\"];"
                )
            }
            (Format::Dot, Label::TypeCount(count)) => {
                writeln!(
                    out,
                    "    \"{source}\" -> \"{target}\" [taillabel=\"{count}\"];"
                )
            }
            (Format::Dot, Label::Implementation { also_referenced }) => {
                let label = implementation_label(*also_referenced);
                writeln!(
                    out,
                    "    \"{source}\" -> \"{target}\" [style=dashed, label=\"{label}\"];"
                )
            }
            (Format::Mermaid, Label::Implementation { also_referenced }) => {
                let label = implementation_label(*also_referenced);
                writeln!(out, "    {source} -. {label} .-> {target}")
            }
            (Format::Mermaid, Label::None) => writeln!(out, "    {source} --> {target}"),
            (Format::Mermaid, Label::Text(label)) => {
                writeln!(out, "    {source} -->|\"{label}\"| {target}")
            }
            (Format::Mermaid, Label::TypeCount(count)) => {
                writeln!(out, "    {source} --|{count}|--> {target}")
            }
        }
        .unwrap();
    }
}

fn implementation_label(also_referenced: bool) -> &'static str {
    if also_referenced {
        "impl + ref"
    } else {
        "impl"
    }
}

#[derive(Default)]
struct Relations {
    implements: bool,
    references: bool,
}

impl Relations {
    fn add(&mut self, diagram: Option<&DiagramDetails>, source: &str, package: &str, target: &str) {
        let implementation = diagram
            .and_then(|diagram| diagram.trait_implementations.get(source))
            .and_then(|implementations| {
                implementations
                    .iter()
                    .find(|edge| edge.package == package && edge.symbol == target)
            });
        if let Some(implementation) = implementation {
            self.implements = true;
            self.references |= implementation.also_referenced;
        } else {
            self.references = true;
        }
    }

    fn label(&self) -> Label {
        if self.implements {
            Label::Implementation {
                also_referenced: self.references,
            }
        } else {
            Label::None
        }
    }
}

fn cargo_edges<'a>(
    edges: &mut Vec<Edge<'a>>,
    node: &'a Node<'a>,
    destinations: &BTreeSet<String>,
    nodes: &HashMap<&str, &'a Node<'a>>,
) {
    let details = node
        .entry
        .details
        .as_ref()
        .expect("Cargo view has source details");
    let symbol_destinations: HashSet<_> = details
        .external_depends_on
        .values()
        .flat_map(|packages| packages.keys())
        .collect();
    for destination in destinations {
        let label = if symbol_destinations.contains(destination) {
            Label::None
        } else {
            Label::Text("no resolved symbol edge".to_string())
        };
        edges.push(Edge {
            source: &node.id,
            target: &nodes[destination.as_str()].id,
            label,
        });
    }
}

fn source_edges<'a>(
    edges: &mut Vec<Edge<'a>>,
    package: &str,
    node: &'a Node<'a>,
    nodes: &HashMap<&str, &'a Node<'a>>,
    diagram: Option<&DiagramDetails>,
    count_symbols: bool,
) {
    let Some(details) = &node.entry.details else {
        return;
    };
    if node.expanded() {
        for (source, targets) in &details.internal_depends_on {
            for target in targets {
                let mut relation = Relations::default();
                relation.add(diagram, source, package, target);
                edges.push(Edge {
                    source: node.symbol(source),
                    target: node.symbol(target),
                    label: relation.label(),
                });
            }
        }
    }

    let mut individual = BTreeMap::<_, Relations>::new();
    let mut packages = BTreeMap::<&str, usize>::new();
    for (source, dependencies) in &details.external_depends_on {
        for (destination, targets) in dependencies {
            let Some(target_node) = nodes.get(destination.as_str()) else {
                continue;
            };
            if node.expanded() || target_node.expanded() {
                for target in targets {
                    individual
                        .entry((node.symbol(source), target_node.symbol(target)))
                        .or_default()
                        .add(diagram, source, destination, target);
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
    for ((source, target), relations) in individual {
        edges.push(Edge {
            source,
            target,
            label: relations.label(),
        });
    }
    for (target, count) in packages {
        edges.push(Edge {
            source: &node.id,
            target,
            label: if count_symbols {
                Label::Text(count.to_string())
            } else {
                Label::TypeCount(count)
            },
        });
    }
}
