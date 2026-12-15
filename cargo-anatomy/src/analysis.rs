use crate::source::{item_attrs, prune_expr, Cfg, Host};
use crate::{
    evaluate_metrics_with, ClassInfo, ClassKind, CrateDetail, CrateKind, DiagramDetails,
    EvaluationThresholds, IncomingCounts, Metrics, TraitImplementation,
};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use syn::visit::{self, Visit};
use syn::{Expr, File, Item, Pat, Type, Visibility};

type ScopeId = usize;
type SymbolId = usize;

pub(crate) struct CrateInput<'a> {
    pub(crate) name: String,
    pub(crate) kind: CrateKind,
    pub(crate) targets: Vec<TargetInput<'a>>,
    pub(crate) library: Option<usize>,
    pub(crate) dependencies: HashMap<String, usize>,
    pub(crate) anyhow_aliases: Vec<String>,
}

pub(crate) struct TargetInput<'a> {
    pub(crate) name: String,
    pub(crate) files: Vec<&'a File>,
}

#[derive(Clone, Copy)]
enum Kind {
    Class(ClassKind),
    Value,
}

impl Kind {
    fn is_type(self) -> bool {
        matches!(
            self,
            Self::Class(
                ClassKind::Struct | ClassKind::Enum | ClassKind::Trait | ClassKind::TypeAlias
            )
        )
    }

    fn counts_as_class(self) -> bool {
        matches!(self, Self::Class(kind) if !matches!(kind, ClassKind::Macro))
    }

    fn namespace(self, namespace: Namespace) -> bool {
        match namespace {
            Namespace::Any => true,
            Namespace::Type => self.is_type(),
            Namespace::Value => !matches!(self, Self::Class(ClassKind::Macro)),
            Namespace::Macro => matches!(self, Self::Class(ClassKind::Macro)),
            Namespace::Pattern => false,
        }
    }
}

struct Symbol {
    name: String,
    scope: ScopeId,
    kind: Kind,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Binding {
    Module(ScopeId),
    Symbol(SymbolId),
}

struct Member {
    binding: Binding,
    public: bool,
}

struct Import {
    path: Vec<String>,
    absolute: bool,
    public: bool,
}

#[derive(Default)]
struct Scope {
    package: usize,
    root: ScopeId,
    module: ScopeId,
    module_parent: Option<ScopeId>,
    lexical_parent: Option<ScopeId>,
    path: Vec<String>,
    members: HashMap<String, Vec<Member>>,
    imports: HashMap<String, Vec<Import>>,
    globs: Vec<Import>,
    externs: HashMap<String, ScopeId>,
}

#[derive(Default)]
struct Index {
    scopes: Vec<Scope>,
    symbols: Vec<Symbol>,
    items: HashMap<*const Item, SymbolId>,
    modules: HashMap<*const syn::ItemMod, ScopeId>,
    blocks: HashMap<*const syn::Block, ScopeId>,
    bare_patterns: HashSet<SymbolId>,
    unit_variants: HashMap<SymbolId, HashSet<String>>,
    anyhow_roots: HashSet<ScopeId>,
    // The standalone API receives a set of external type names without Cargo identities.
    unqualified_external: HashMap<String, SymbolId>,
}

impl Index {
    fn build(crates: &[CrateInput<'_>], cfg: &Cfg<'_>) -> (Self, Vec<Vec<ScopeId>>) {
        let mut index = Self::default();
        let roots: Vec<Vec<_>> = crates
            .iter()
            .enumerate()
            .map(|(package, input)| {
                input
                    .targets
                    .iter()
                    .map(|_| {
                        let root = index.scopes.len();
                        index.scopes.push(Scope {
                            package,
                            root,
                            module: root,
                            ..Scope::default()
                        });
                        root
                    })
                    .collect()
            })
            .collect();
        let mut anyhow_stub = None;
        for (package, input) in crates.iter().enumerate() {
            let mut externs: HashMap<_, _> = input
                .dependencies
                .iter()
                .filter_map(|(name, &dependency)| {
                    let library = crates[dependency].library?;
                    Some((name.clone(), roots[dependency][library]))
                })
                .collect();
            for alias in &input.anyhow_aliases {
                let root = *externs.entry(alias.clone()).or_insert_with(|| {
                    *anyhow_stub.get_or_insert_with(|| index.unselected_anyhow(crates.len() + 1))
                });
                index.anyhow_roots.insert(root);
            }
            for (target, &root) in roots[package].iter().enumerate() {
                index.scopes[root].externs = externs.clone();
                if let Some(library) = input.library.filter(|&library| library != target) {
                    let name = input.targets[library].name.clone();
                    index.scopes[root]
                        .externs
                        .insert(name, roots[package][library]);
                }
                let mut collector = Collect {
                    index: &mut index,
                    scope: root,
                    cfg,
                };
                for file in &input.targets[target].files {
                    collector.visit_file(file);
                }
            }
        }
        (index, roots)
    }

    // Give the resolver a binding for ensure! when Cargo knows the crate
    // but its source is outside the packages selected for the graph.
    fn unselected_anyhow(&mut self, package: usize) -> ScopeId {
        let root = self.scopes.len();
        self.scopes.push(Scope {
            package,
            root,
            module: root,
            ..Scope::default()
        });
        let symbol = self.add_symbol(root, "ensure".into(), Kind::Class(ClassKind::Macro));
        self.scopes[root].members.insert(
            "ensure".into(),
            vec![Member {
                binding: Binding::Symbol(symbol),
                public: true,
            }],
        );
        root
    }

    fn add_symbol(&mut self, scope: ScopeId, name: String, kind: Kind) -> SymbolId {
        let id = self.symbols.len();
        self.symbols.push(Symbol { scope, name, kind });
        id
    }

    fn package(&self, id: SymbolId) -> usize {
        self.scopes[self.symbols[id].scope].package
    }

    fn is_unit_variant(&self, owner: SymbolId, name: &str) -> bool {
        self.unit_variants
            .get(&owner)
            .is_some_and(|variants| variants.contains(name))
    }

    fn module_path(
        &self,
        symbol: &Symbol,
        package: &CrateInput<'_>,
        roots: &[ScopeId],
    ) -> Vec<String> {
        let scope = &self.scopes[symbol.scope];
        let mut module = &self.scopes[scope.module];
        let mut path = Vec::new();
        while let Some(parent) = module.module_parent {
            let parent = &self.scopes[parent];
            path.push(module.path[parent.path.len()..].join("::"));
            module = parent;
        }
        if roots.len() > 1 {
            path.push(target_label(package, roots, scope.root));
        }
        path.reverse();
        path
    }

    fn paths(&self, crates: &[CrateInput<'_>], roots: &[Vec<ScopeId>]) -> Vec<String> {
        let mut leaves = HashMap::new();
        let mut qualified = HashMap::new();
        let module_paths: Vec<_> = self
            .symbols
            .iter()
            .map(|symbol| {
                let scope = &self.scopes[symbol.scope];
                let path = scope
                    .path
                    .iter()
                    .map(String::as_str)
                    .chain([symbol.name.as_str()])
                    .collect::<Vec<_>>()
                    .join("::");
                *leaves
                    .entry((scope.package, symbol.name.as_str()))
                    .or_insert(0) += 1;
                *qualified.entry((scope.package, path.clone())).or_insert(0) += 1;
                path
            })
            .collect();

        let mut used = HashMap::new();
        self.symbols
            .iter()
            .zip(module_paths)
            .map(|(symbol, path)| {
                let scope = &self.scopes[symbol.scope];
                let mut label = if leaves[&(scope.package, symbol.name.as_str())] == 1 {
                    symbol.name.clone()
                } else if qualified[&(scope.package, path.clone())] == 1 {
                    path
                } else {
                    let target =
                        target_label(&crates[scope.package], &roots[scope.package], scope.root);
                    format!("{target}::{path}")
                };
                let count = used.entry((scope.package, label.clone())).or_insert(0);
                *count += 1;
                if *count > 1 {
                    label = format!("{label}#{}", *count);
                }
                label
            })
            .collect()
    }
}

fn target_label(package: &CrateInput<'_>, roots: &[ScopeId], root: ScopeId) -> String {
    let target = roots
        .iter()
        .position(|&candidate| candidate == root)
        .expect("symbol belongs to an indexed Cargo target");
    let kind = if package.library == Some(target) {
        "lib"
    } else {
        "bin"
    };
    format!("{kind}:{}", package.targets[target].name)
}

struct Collect<'a> {
    index: &'a mut Index,
    scope: ScopeId,
    cfg: &'a Cfg<'a>,
}

impl Collect<'_> {
    fn member(&mut self, scope: ScopeId, name: String, binding: Binding, public: bool) {
        self.index.scopes[scope]
            .members
            .entry(name)
            .or_default()
            .push(Member { binding, public });
    }

    fn add_import(&mut self, path: &[String], alias: Option<String>, absolute: bool, public: bool) {
        let scope = &mut self.index.scopes[self.scope];
        let import = Import {
            path: path.to_vec(),
            absolute,
            public,
        };
        match alias {
            Some(alias) if alias != "_" => scope.imports.entry(alias).or_default().push(import),
            None => scope.globs.push(import),
            _ => {}
        }
    }
}

pub(crate) fn visit_imports(
    tree: &syn::UseTree,
    path: &mut Vec<String>,
    visit: &mut impl FnMut(&[String], Option<String>),
) {
    match tree {
        syn::UseTree::Path(branch) => {
            path.push(ident(&branch.ident));
            visit_imports(&branch.tree, path, visit);
            path.pop();
        }
        syn::UseTree::Group(group) => {
            for tree in &group.items {
                visit_imports(tree, path, visit);
            }
        }
        syn::UseTree::Name(name) => {
            let name = ident(&name.ident);
            if name == "self" && !path.is_empty() {
                visit(path, path.last().cloned());
            } else {
                path.push(name.clone());
                visit(path, Some(name));
                path.pop();
            }
        }
        syn::UseTree::Rename(rename) => {
            let name = ident(&rename.ident);
            let alias = Some(ident(&rename.rename));
            if name == "self" && !path.is_empty() {
                visit(path, alias);
            } else {
                path.push(name);
                visit(path, alias);
                path.pop();
            }
        }
        syn::UseTree::Glob(_) => visit(path, None),
    }
}

impl<'ast> Visit<'ast> for Collect<'_> {
    fn visit_file(&mut self, file: &'ast File) {
        if self.cfg.active(&file.attrs) {
            visit::visit_file(self, file);
        }
    }

    fn visit_item(&mut self, item: &'ast Item) {
        let attrs = item_attrs(item);
        if !self.cfg.active(attrs) {
            return;
        }
        let definition = match item {
            Item::Struct(item) => Some((
                &item.ident,
                Kind::Class(ClassKind::Struct),
                public(&item.vis),
            )),
            Item::Enum(item) => {
                Some((&item.ident, Kind::Class(ClassKind::Enum), public(&item.vis)))
            }
            Item::Trait(item) => Some((
                &item.ident,
                Kind::Class(ClassKind::Trait),
                public(&item.vis),
            )),
            Item::Type(item) => Some((
                &item.ident,
                Kind::Class(ClassKind::TypeAlias),
                public(&item.vis),
            )),
            Item::Fn(item) => Some((
                &item.sig.ident,
                Kind::Class(ClassKind::Function),
                public(&item.vis),
            )),
            Item::Const(item) => Some((&item.ident, Kind::Value, public(&item.vis))),
            Item::Static(item) => Some((&item.ident, Kind::Value, public(&item.vis))),
            Item::Macro(item) => item
                .ident
                .as_ref()
                .map(|ident| (ident, Kind::Class(ClassKind::Macro), false)),
            _ => None,
        };
        if let Some((name, kind, public)) = definition {
            let name = ident(name);
            let id = self.index.add_symbol(self.scope, name.clone(), kind);
            match item {
                Item::Const(_)
                | Item::Struct(syn::ItemStruct {
                    fields: syn::Fields::Unit,
                    ..
                }) => {
                    self.index.bare_patterns.insert(id);
                }
                Item::Enum(item) => {
                    let variants: HashSet<_> = item
                        .variants
                        .iter()
                        .filter(|variant| matches!(variant.fields, syn::Fields::Unit))
                        .map(|variant| ident(&variant.ident))
                        .collect();
                    if !variants.is_empty() {
                        self.index.unit_variants.insert(id, variants);
                    }
                }
                _ => {}
            }
            self.index.items.insert(item, id);
            self.member(self.scope, name.clone(), Binding::Symbol(id), public);
            if matches!(kind, Kind::Class(ClassKind::Macro))
                && attrs
                    .iter()
                    .any(|attr| attr.path().is_ident("macro_export"))
            {
                let root = self.index.scopes[self.scope].root;
                self.member(root, name, Binding::Symbol(id), true);
            }
        }
        visit::visit_item(self, item);
    }

    fn visit_item_mod(&mut self, item: &'ast syn::ItemMod) {
        let parent = &self.index.scopes[self.scope];
        let id = self.index.scopes.len();
        let name = ident(&item.ident);
        let mut path = parent.path.clone();
        path.push(name.clone());
        self.index.scopes.push(Scope {
            package: parent.package,
            root: parent.root,
            module: id,
            module_parent: Some(parent.module),
            path,
            ..Scope::default()
        });
        self.member(self.scope, name, Binding::Module(id), public(&item.vis));
        self.index.modules.insert(item, id);
        let previous = std::mem::replace(&mut self.scope, id);
        visit::visit_item_mod(self, item);
        self.scope = previous;
    }

    fn visit_item_use(&mut self, item: &'ast syn::ItemUse) {
        let absolute = item.leading_colon.is_some();
        let public = public(&item.vis);
        visit_imports(&item.tree, &mut Vec::new(), &mut |path, alias| {
            self.add_import(path, alias, absolute, public);
        });
    }

    fn visit_item_extern_crate(&mut self, item: &'ast syn::ItemExternCrate) {
        let name = ident(&item.ident);
        let alias = item
            .rename
            .as_ref()
            .map_or_else(|| name.clone(), |(_, alias)| ident(alias));
        self.add_import(&[name], Some(alias), true, public(&item.vis));
    }

    fn visit_block(&mut self, block: &'ast syn::Block) {
        if !block
            .stmts
            .iter()
            .any(|stmt| matches!(stmt, syn::Stmt::Item(_)))
        {
            visit::visit_block(self, block);
            return;
        }
        let parent = &self.index.scopes[self.scope];
        let id = self.index.scopes.len();
        let mut path = parent.path.clone();
        path.push(format!("{{{id}}}"));
        self.index.scopes.push(Scope {
            package: parent.package,
            root: parent.root,
            module: parent.module,
            lexical_parent: Some(self.scope),
            path,
            ..Scope::default()
        });
        self.index.blocks.insert(block, id);
        let previous = std::mem::replace(&mut self.scope, id);
        visit::visit_block(self, block);
        self.scope = previous;
    }
}

fn public(visibility: &Visibility) -> bool {
    matches!(visibility, Visibility::Public(_))
}

fn ident(name: &syn::Ident) -> String {
    let name = name.to_string();
    name.strip_prefix("r#").unwrap_or(&name).to_owned()
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Namespace {
    Any,
    Type,
    Value,
    Macro,
    Pattern,
}

type Visiting = HashSet<(ScopeId, String, Namespace, bool)>;

struct Resolver<'a>(&'a Index);

impl Resolver<'_> {
    fn symbol(&self, scope: ScopeId, path: &syn::Path, namespace: Namespace) -> Option<SymbolId> {
        let names: Vec<_> = path
            .segments
            .iter()
            .map(|segment| ident(&segment.ident))
            .collect();
        let binding = self.resolve(
            scope,
            &names,
            path.leading_colon.is_some(),
            namespace,
            &mut Visiting::new(),
        );
        match binding {
            Some(Binding::Symbol(id)) => Some(id),
            None if matches!(
                namespace,
                Namespace::Type | Namespace::Value | Namespace::Any
            ) && !matches!(names.first()?.as_str(), "crate" | "self" | "super") =>
            {
                self.0.unqualified_external.get(names.last()?).copied()
            }
            _ => None,
        }
    }

    fn macro_operands(&self, scope: ScopeId, path: &syn::Path) -> Option<usize> {
        if let Some(id) = self.symbol(scope, path, Namespace::Macro) {
            let symbol = &self.0.symbols[id];
            let root = self.0.scopes[symbol.scope].root;
            return (symbol.kind.namespace(Namespace::Macro)
                && symbol.name == "ensure"
                && self.0.anyhow_roots.contains(&root))
            .then_some(1);
        }
        let name = ident(path.get_ident()?);
        let count = match name.as_str() {
            "assert" | "debug_assert" => 1,
            "assert_eq" | "assert_ne" | "debug_assert_eq" | "debug_assert_ne" => 2,
            _ => return None,
        };
        // An import of a macro outside the graph may be unresolved. Also
        // check containing modules for textually scoped macro_rules names.
        let scopes = std::iter::successors(Some(scope), |&id| {
            let scope = &self.0.scopes[id];
            scope.lexical_parent.or(scope.module_parent)
        });
        for id in scopes {
            let scope = &self.0.scopes[id];
            if scope.imports.contains_key(&name)
                || !scope.globs.is_empty()
                || scope.members.get(&name).is_some_and(|members| {
                    members.iter().any(|member| match member.binding {
                        Binding::Symbol(id) => self.0.symbols[id].kind.namespace(Namespace::Macro),
                        Binding::Module(_) => false,
                    })
                })
            {
                return None;
            }
        }
        Some(count)
    }

    fn resolve(
        &self,
        scope: ScopeId,
        path: &[String],
        absolute: bool,
        namespace: Namespace,
        visiting: &mut Visiting,
    ) -> Option<Binding> {
        let (first, tail) = path.split_first()?;
        let current = &self.0.scopes[scope];
        let root = &self.0.scopes[current.root];
        let lookup_namespace = if tail.is_empty() {
            namespace
        } else {
            Namespace::Type
        };
        let binding = match (absolute, first.as_str()) {
            (_, "crate") => Binding::Module(current.root),
            (false, "self") => Binding::Module(current.module),
            (false, "super") => Binding::Module(self.0.scopes[current.module].module_parent?),
            (true, _) => Binding::Module(*root.externs.get(first)?),
            _ => self
                .lookup(scope, first, lookup_namespace, false, visiting)
                .or_else(|| root.externs.get(first).copied().map(Binding::Module))?,
        };
        self.follow(current.root, binding, tail, namespace, visiting)
    }

    fn follow(
        &self,
        from_root: ScopeId,
        mut binding: Binding,
        path: &[String],
        namespace: Namespace,
        visiting: &mut Visiting,
    ) -> Option<Binding> {
        for (index, name) in path.iter().enumerate() {
            let scope = match binding {
                Binding::Module(scope) => scope,
                Binding::Symbol(id) if namespace == Namespace::Pattern => {
                    return (index + 1 == path.len() && self.0.is_unit_variant(id, name))
                        .then_some(binding);
                }
                // Associated items and variants couple to the owning class.
                Binding::Symbol(id) => return self.0.symbols[id].kind.is_type().then_some(binding),
            };
            let external = self.0.scopes[scope].root != from_root;
            if name == "super" && !external {
                binding = Binding::Module(self.0.scopes[scope].module_parent?);
            } else {
                let namespace = if index + 1 == path.len() {
                    namespace
                } else {
                    Namespace::Type
                };
                binding = self.lookup(scope, name, namespace, external, visiting)?;
            }
        }
        Some(binding)
    }

    fn lookup(
        &self,
        scope: ScopeId,
        name: &str,
        namespace: Namespace,
        external: bool,
        visiting: &mut Visiting,
    ) -> Option<Binding> {
        let key = (scope, name.to_string(), namespace, external);
        if !visiting.insert(key.clone()) {
            return None;
        }
        let result = self.lookup_in_scope(scope, name, namespace, external, visiting);
        visiting.remove(&key);
        result
    }

    fn lookup_in_scope(
        &self,
        scope: ScopeId,
        name: &str,
        namespace: Namespace,
        external: bool,
        visiting: &mut Visiting,
    ) -> Option<Binding> {
        let data = &self.0.scopes[scope];
        let accept = |binding| match binding {
            Binding::Symbol(id) if namespace == Namespace::Pattern => {
                // A nearer function or value can hide a constant from an outer scope.
                self.0.bare_patterns.contains(&id)
                    || matches!(
                        self.0.symbols[id].kind,
                        Kind::Class(ClassKind::Function) | Kind::Value
                    )
            }
            Binding::Symbol(id) => self.0.symbols[id].kind.namespace(namespace),
            Binding::Module(_) => matches!(namespace, Namespace::Any | Namespace::Type),
        };
        if let Some(binding) = data.members.get(name).and_then(|members| {
            members
                .iter()
                .filter(|member| !external || member.public)
                .find(|member| accept(member.binding))
                .map(|member| member.binding)
        }) {
            return Some(binding);
        }
        if let Some(imports) = data.imports.get(name) {
            for import in imports.iter().filter(|import| !external || import.public) {
                let binding =
                    self.resolve(scope, &import.path, import.absolute, namespace, visiting);
                if let Some(binding) = binding.filter(|&binding| {
                    accept(binding)
                        || (namespace == Namespace::Pattern
                            && matches!(binding, Binding::Symbol(_)))
                }) {
                    return Some(binding);
                }
            }
        }
        let mut found = None;
        for import in data
            .globs
            .iter()
            .filter(|import| !external || import.public)
        {
            let binding = self.resolve(
                scope,
                &import.path,
                import.absolute,
                Namespace::Type,
                visiting,
            );
            let candidate = match binding {
                Some(Binding::Module(target)) => {
                    let foreign = self.0.scopes[target].root != data.root;
                    self.lookup(target, name, namespace, foreign, visiting)
                }
                Some(Binding::Symbol(id)) if namespace == Namespace::Pattern => self
                    .0
                    .is_unit_variant(id, name)
                    .then_some(Binding::Symbol(id)),
                _ => None,
            };
            if let Some(binding) = candidate {
                if found.is_some_and(|previous| previous != binding) {
                    return None;
                }
                found = Some(binding);
            }
        }
        found.or_else(|| {
            data.lexical_parent
                .and_then(|parent| self.lookup(parent, name, namespace, external, visiting))
        })
    }
}

#[derive(Default)]
struct TypeHints {
    fields: HashMap<(SymbolId, String), SymbolId>,
    methods: HashMap<(SymbolId, String), Option<SymbolId>>,
    functions: HashMap<SymbolId, SymbolId>,
}

impl TypeHints {
    fn method(&self, owner: SymbolId, name: &syn::Ident) -> Option<SymbolId> {
        self.methods.get(&(owner, ident(name))).copied().flatten()
    }
}

impl Resolver<'_> {
    fn impl_owner(
        &self,
        scope: ScopeId,
        ty: &Type,
        parameters: &HashMap<String, Option<SymbolId>>,
    ) -> Option<SymbolId> {
        let Type::Path(ty) = ty else {
            return None;
        };
        if ty.qself.is_some()
            || ty
                .path
                .get_ident()
                .is_some_and(|name| parameters.contains_key(&ident(name)))
        {
            return None;
        }
        self.symbol(scope, &ty.path, Namespace::Type)
    }

    fn type_id(
        &self,
        scope: ScopeId,
        ty: &Type,
        owner: Option<SymbolId>,
        parameters: &HashMap<String, Option<SymbolId>>,
    ) -> Option<SymbolId> {
        match ty {
            Type::Path(ty) if ty.qself.is_none() => {
                if let Some(name) = ty.path.get_ident().map(ident) {
                    if name == "Self" {
                        return owner;
                    }
                    if let Some(&bound) = parameters.get(&name) {
                        return bound;
                    }
                }
                self.symbol(scope, &ty.path, Namespace::Type).or_else(|| {
                    let arguments = &ty.path.segments.last()?.arguments;
                    // Unwrap common owning or borrowing wrappers used in return types.
                    let name = ty.path.segments.last()?.ident.to_string();
                    if !matches!(name.as_str(), "Box" | "Rc" | "Arc" | "Pin") {
                        return None;
                    }
                    if let syn::PathArguments::AngleBracketed(arguments) = arguments {
                        arguments.args.iter().find_map(|argument| match argument {
                            syn::GenericArgument::Type(ty) => {
                                self.type_id(scope, ty, owner, parameters)
                            }
                            _ => None,
                        })
                    } else {
                        None
                    }
                })
            }
            Type::Reference(ty) => self.type_id(scope, &ty.elem, owner, parameters),
            Type::Ptr(ty) => self.type_id(scope, &ty.elem, owner, parameters),
            Type::Paren(ty) => self.type_id(scope, &ty.elem, owner, parameters),
            Type::Group(ty) => self.type_id(scope, &ty.elem, owner, parameters),
            Type::TraitObject(ty) => self.bounds(scope, &ty.bounds),
            Type::ImplTrait(ty) => self.bounds(scope, &ty.bounds),
            _ => None,
        }
    }

    fn bounds(
        &self,
        scope: ScopeId,
        bounds: &syn::punctuated::Punctuated<syn::TypeParamBound, syn::Token![+]>,
    ) -> Option<SymbolId> {
        bounds.iter().find_map(|bound| match bound {
            syn::TypeParamBound::Trait(bound) => self.symbol(scope, &bound.path, Namespace::Type),
            _ => None,
        })
    }

    fn parameters(
        &self,
        scope: ScopeId,
        generics: &syn::Generics,
    ) -> HashMap<String, Option<SymbolId>> {
        let mut parameters: HashMap<_, _> = generics
            .type_params()
            .map(|param| (ident(&param.ident), self.bounds(scope, &param.bounds)))
            .collect();
        if let Some(clause) = &generics.where_clause {
            for predicate in &clause.predicates {
                if let syn::WherePredicate::Type(predicate) = predicate {
                    if let Type::Path(ty) = &predicate.bounded_ty {
                        if let Some(name) = ty.path.get_ident().map(ident) {
                            if let Some(bound) = parameters.get_mut(&name) {
                                if bound.is_none() {
                                    *bound = self.bounds(scope, &predicate.bounds);
                                }
                            }
                        }
                    }
                }
            }
        }
        parameters
    }
}

struct HintCollector<'a> {
    resolver: Resolver<'a>,
    hints: &'a mut TypeHints,
    scope: ScopeId,
    cfg: &'a Cfg<'a>,
}

impl HintCollector<'_> {
    fn return_type(
        &self,
        sig: &syn::Signature,
        owner: Option<SymbolId>,
        container: &syn::Generics,
    ) -> Option<SymbolId> {
        let syn::ReturnType::Type(_, ty) = &sig.output else {
            return None;
        };
        let mut parameters = self.resolver.parameters(self.scope, container);
        parameters.extend(self.resolver.parameters(self.scope, &sig.generics));
        self.resolver.type_id(self.scope, ty, owner, &parameters)
    }

    fn add_method(&mut self, sig: &syn::Signature, owner: SymbolId, generics: &syn::Generics) {
        if let Some(return_type) = self.return_type(sig, Some(owner), generics) {
            self.hints
                .methods
                .entry((owner, ident(&sig.ident)))
                .and_modify(|existing| {
                    if *existing != Some(return_type) {
                        *existing = None;
                    }
                })
                .or_insert(Some(return_type));
        }
    }
}

impl<'ast> Visit<'ast> for HintCollector<'_> {
    fn visit_item(&mut self, item: &'ast Item) {
        if !self.cfg.active(item_attrs(item)) {
            return;
        }
        let owner = self.resolver.0.items.get(&(item as *const Item)).copied();
        match item {
            Item::Struct(item) => {
                if let Some(owner) = owner {
                    let parameters = self.resolver.parameters(self.scope, &item.generics);
                    for (index, field) in item.fields.iter().enumerate() {
                        if let Some(ty) =
                            self.resolver
                                .type_id(self.scope, &field.ty, Some(owner), &parameters)
                        {
                            let name = field
                                .ident
                                .as_ref()
                                .map_or_else(|| index.to_string(), ident);
                            self.hints.fields.insert((owner, name), ty);
                        }
                    }
                }
            }
            Item::Impl(item) => {
                let parameters = self.resolver.parameters(self.scope, &item.generics);
                if let Some(owner) =
                    self.resolver
                        .impl_owner(self.scope, &item.self_ty, &parameters)
                {
                    for member in &item.items {
                        if let syn::ImplItem::Fn(method) = member {
                            self.add_method(&method.sig, owner, &item.generics);
                        }
                    }
                }
            }
            Item::Trait(item) => {
                if let Some(owner) = owner {
                    for member in &item.items {
                        if let syn::TraitItem::Fn(method) = member {
                            self.add_method(&method.sig, owner, &item.generics);
                        }
                    }
                }
            }
            Item::Fn(item) => {
                if let Some(owner) = owner {
                    if let Some(return_type) =
                        self.return_type(&item.sig, None, &syn::Generics::default())
                    {
                        self.hints.functions.insert(owner, return_type);
                    }
                }
            }
            _ => {}
        }
        visit::visit_item(self, item);
    }

    fn visit_item_mod(&mut self, item: &'ast syn::ItemMod) {
        let previous = std::mem::replace(
            &mut self.scope,
            self.resolver.0.modules[&(item as *const syn::ItemMod)],
        );
        visit::visit_item_mod(self, item);
        self.scope = previous;
    }

    fn visit_block(&mut self, block: &'ast syn::Block) {
        let previous = self.scope;
        if let Some(&scope) = self.resolver.0.blocks.get(&(block as *const syn::Block)) {
            self.scope = scope;
        }
        visit::visit_block(self, block);
        self.scope = previous;
    }
}

struct References<'a> {
    resolver: Resolver<'a>,
    hints: &'a TypeHints,
    edges: &'a mut HashSet<(SymbolId, SymbolId)>,
    implementations: &'a mut HashSet<(SymbolId, SymbolId)>,
    scope: ScopeId,
    cfg: &'a Cfg<'a>,
    owner: Option<SymbolId>,
    namespace: Namespace,
    generic_types: HashMap<String, Option<SymbolId>>,
    locals: Vec<HashMap<String, Option<SymbolId>>>,
}

impl References<'_> {
    fn record(&mut self, target: SymbolId) {
        if let Some(owner) = self.owner.filter(|&owner| owner != target) {
            self.edges.insert((owner, target));
        }
    }

    fn path_target(&self, path: &syn::Path) -> Option<SymbolId> {
        let name = ident(&path.segments.first()?.ident);
        let shadowed = path.leading_colon.is_none()
            && (self.generic_types.contains_key(&name)
                || (self.namespace == Namespace::Value
                    && path.segments.len() == 1
                    && self.local(&name).is_some()));
        if shadowed {
            return None;
        }
        self.resolver.symbol(self.scope, path, self.namespace)
    }

    fn visit_impl_trait(&mut self, path: &syn::Path, positive: bool) {
        if let Some(target) = self.path_target(path) {
            if positive
                && matches!(
                    self.resolver.0.symbols[target].kind,
                    Kind::Class(ClassKind::Trait)
                )
            {
                if let Some(owner) = self.owner.filter(|&owner| owner != target) {
                    self.implementations.insert((owner, target));
                }
            } else {
                self.record(target);
            }
        }
        // A generic argument in the trait path is a separate reference.
        visit::visit_path(self, path);
    }

    fn with_generics(&mut self, generics: &syn::Generics, visit: impl FnOnce(&mut Self)) {
        let previous = self.generic_types.clone();
        self.generic_types
            .extend(self.resolver.parameters(self.scope, generics));
        visit(self);
        self.generic_types = previous;
    }

    fn with_signature(&mut self, sig: &syn::Signature, visit_body: impl FnOnce(&mut Self)) {
        // A nested item function cannot capture variables from the enclosing body.
        let outer_locals = std::mem::take(&mut self.locals);
        self.with_generics(&sig.generics, |this| {
            this.visit_signature(sig);
            this.with_local_scope(|this| {
                for arg in &sig.inputs {
                    if let syn::FnArg::Typed(arg) = arg {
                        let ty = this.resolver.type_id(
                            this.scope,
                            &arg.ty,
                            this.owner,
                            &this.generic_types,
                        );
                        this.bind_pattern(&arg.pat, ty);
                    }
                }
                visit_body(this);
            });
        });
        self.locals = outer_locals;
    }

    fn with_local_scope(&mut self, visit: impl FnOnce(&mut Self)) {
        self.locals.push(HashMap::new());
        visit(self);
        self.locals.pop();
    }

    fn bind_pattern(&mut self, pattern: &Pat, ty: Option<SymbolId>) {
        let elements = match pattern {
            Pat::Ident(binding) => {
                let name = ident(&binding.ident);
                let path = if binding.by_ref.is_none()
                    && binding.mutability.is_none()
                    && binding.subpat.is_none()
                {
                    self.resolver.lookup(
                        self.scope,
                        &name,
                        Namespace::Pattern,
                        false,
                        &mut Visiting::new(),
                    )
                } else {
                    None
                };
                if let Some(Binding::Symbol(target)) = path {
                    if self.resolver.0.bare_patterns.contains(&target)
                        || matches!(
                            self.resolver.0.symbols[target].kind,
                            Kind::Class(ClassKind::Enum)
                        )
                    {
                        self.record(target);
                        return;
                    }
                }
                if let Some(locals) = self.locals.last_mut() {
                    locals.insert(name, ty);
                }
                if let Some((_, subpattern)) = &binding.subpat {
                    self.bind_pattern(subpattern, ty);
                }
                return;
            }
            Pat::Type(pattern) => {
                let ty =
                    self.resolver
                        .type_id(self.scope, &pattern.ty, self.owner, &self.generic_types);
                return self.bind_pattern(&pattern.pat, ty);
            }
            Pat::Paren(pattern) => return self.bind_pattern(&pattern.pat, ty),
            Pat::Reference(pattern) => return self.bind_pattern(&pattern.pat, ty),
            Pat::Or(pattern) => {
                for case in &pattern.cases {
                    self.bind_pattern(case, ty);
                }
                return;
            }
            Pat::Struct(pattern) => {
                for field in &pattern.fields {
                    self.bind_pattern(&field.pat, None);
                }
                return;
            }
            Pat::Slice(pattern) => &pattern.elems,
            Pat::Tuple(pattern) => &pattern.elems,
            Pat::TupleStruct(pattern) => &pattern.elems,
            _ => return,
        };
        for element in elements {
            self.bind_pattern(element, None);
        }
    }

    fn visit_condition(&mut self, condition: &Expr) {
        match condition {
            Expr::Let(binding) => {
                self.visit_pat(&binding.pat);
                self.visit_expr(&binding.expr);
                let ty = self.infer(&binding.expr);
                self.bind_pattern(&binding.pat, ty);
            }
            Expr::Binary(expr) if matches!(expr.op, syn::BinOp::And(_)) => {
                // Each binding is visible to the remaining conditions in this chain.
                self.visit_condition(&expr.left);
                self.visit_condition(&expr.right);
            }
            condition => self.visit_expr(condition),
        }
    }

    fn with_namespace(&mut self, namespace: Namespace, visit: impl FnOnce(&mut Self)) {
        let previous = std::mem::replace(&mut self.namespace, namespace);
        visit(self);
        self.namespace = previous;
    }

    fn local(&self, name: &str) -> Option<Option<SymbolId>> {
        self.locals
            .iter()
            .rev()
            .find_map(|locals| locals.get(name).copied())
    }

    fn infer(&self, expr: &syn::Expr) -> Option<SymbolId> {
        match expr {
            syn::Expr::Path(expr) => {
                if let Some(name) = expr.path.get_ident().map(ident) {
                    if name == "self" {
                        return self.owner;
                    }
                    if let Some(ty) = self.local(&name) {
                        return ty;
                    }
                }
                self.resolver
                    .symbol(self.scope, &expr.path, Namespace::Value)
            }
            syn::Expr::Call(call) => {
                let syn::Expr::Path(func) = &*call.func else {
                    return None;
                };
                if func
                    .path
                    .get_ident()
                    .is_some_and(|name| self.local(&ident(name)).is_some())
                {
                    return None;
                }
                let target = self
                    .resolver
                    .symbol(self.scope, &func.path, Namespace::Value)?;
                if let Some(&ty) = self.hints.functions.get(&target) {
                    return Some(ty);
                }
                if func.path.segments.len() > 1 {
                    let mut owner_path = func.path.clone();
                    let method = owner_path.segments.pop()?;
                    owner_path.segments.pop_punct();
                    if self
                        .resolver
                        .symbol(self.scope, &owner_path, Namespace::Type)
                        == Some(target)
                    {
                        return self.hints.method(target, &method.ident).or_else(|| {
                            matches!(
                                self.resolver.0.symbols[target].kind,
                                Kind::Class(ClassKind::Enum)
                            )
                            .then_some(target)
                        });
                    }
                }
                self.resolver.0.symbols[target]
                    .kind
                    .is_type()
                    .then_some(target)
            }
            syn::Expr::MethodCall(call) => {
                self.hints.method(self.infer(&call.receiver)?, &call.method)
            }
            syn::Expr::Field(field) => {
                let name = match &field.member {
                    syn::Member::Named(name) => ident(name),
                    syn::Member::Unnamed(index) => index.index.to_string(),
                };
                self.hints
                    .fields
                    .get(&(self.infer(&field.base)?, name))
                    .copied()
            }
            syn::Expr::Struct(expr) => {
                self.resolver
                    .symbol(self.scope, &expr.path, Namespace::Type)
            }
            syn::Expr::Paren(expr) => self.infer(&expr.expr),
            syn::Expr::Reference(expr) => self.infer(&expr.expr),
            _ => None,
        }
    }
}

impl<'ast> Visit<'ast> for References<'_> {
    fn visit_item(&mut self, item: &'ast Item) {
        if !self.cfg.active(item_attrs(item)) {
            return;
        }
        let previous = self.owner;
        if let Some(&symbol) = self.resolver.0.items.get(&(item as *const Item)) {
            self.owner = Some(symbol);
        }
        let generics = match item {
            Item::Struct(item) => Some(&item.generics),
            Item::Enum(item) => Some(&item.generics),
            Item::Trait(item) => Some(&item.generics),
            Item::Type(item) => Some(&item.generics),
            _ => None,
        };
        if let Some(generics) = generics {
            self.with_generics(generics, |this| visit::visit_item(this, item));
        } else {
            visit::visit_item(self, item);
        }
        self.owner = previous;
    }

    fn visit_item_impl(&mut self, item: &'ast syn::ItemImpl) {
        self.with_generics(&item.generics, |this| {
            let previous = this.owner;
            this.owner = this
                .resolver
                .impl_owner(this.scope, &item.self_ty, &this.generic_types)
                .filter(|&owner| {
                    this.resolver.0.package(owner) == this.resolver.0.scopes[this.scope].package
                });
            this.visit_generics(&item.generics);
            if let Some((path, _)) = &item.trait_ {
                this.with_namespace(Namespace::Type, |this| {
                    this.visit_impl_trait(path, item.modifiers.polarity.is_none());
                });
            }
            this.visit_type(&item.self_ty);
            for item in &item.items {
                this.visit_impl_item(item);
            }
            this.owner = previous;
        });
    }

    fn visit_item_fn(&mut self, item: &'ast syn::ItemFn) {
        self.with_signature(&item.sig, |this| this.visit_block(&item.block));
    }

    fn visit_impl_item_fn(&mut self, item: &'ast syn::ImplItemFn) {
        if self.cfg.active(&item.attrs) {
            self.with_signature(&item.sig, |this| this.visit_block(&item.block));
        }
    }

    fn visit_trait_item_fn(&mut self, item: &'ast syn::TraitItemFn) {
        if self.cfg.active(&item.attrs) {
            self.with_signature(&item.sig, |this| {
                if let Some(block) = &item.default {
                    this.visit_block(block);
                }
            });
        }
    }

    fn visit_item_mod(&mut self, item: &'ast syn::ItemMod) {
        let previous = std::mem::replace(
            &mut self.scope,
            self.resolver.0.modules[&(item as *const syn::ItemMod)],
        );
        visit::visit_item_mod(self, item);
        self.scope = previous;
    }

    fn visit_block(&mut self, block: &'ast syn::Block) {
        let previous = self.scope;
        if let Some(&scope) = self.resolver.0.blocks.get(&(block as *const syn::Block)) {
            self.scope = scope;
        } else if block
            .stmts
            .iter()
            .any(|stmt| matches!(stmt, syn::Stmt::Item(_)))
        {
            // A block parsed from macro arguments has no index for its items.
            // They can shadow enclosing imports and definitions.
            return;
        }
        self.with_local_scope(|this| visit::visit_block(this, block));
        self.scope = previous;
    }

    fn visit_local(&mut self, local: &'ast syn::Local) {
        visit::visit_local(self, local);
        let ty = local.init.as_ref().and_then(|init| self.infer(&init.expr));
        self.bind_pattern(&local.pat, ty);
    }

    fn visit_expr_closure(&mut self, expr: &'ast syn::ExprClosure) {
        if let Some(lifetimes) = &expr.lifetimes {
            self.visit_bound_lifetimes(lifetimes);
        }
        for pattern in &expr.inputs {
            self.visit_pat(pattern);
        }
        self.visit_return_type(&expr.output);
        self.with_local_scope(|this| {
            for pattern in &expr.inputs {
                this.bind_pattern(pattern, None);
            }
            this.visit_expr(&expr.body);
        });
    }

    fn visit_arm(&mut self, arm: &'ast syn::Arm) {
        let (pattern, guard) = match &arm.pat {
            Pat::Guard(guard) => (&*guard.pat, Some(&*guard.guard)),
            pattern => (pattern, None),
        };
        self.visit_pat(pattern);
        self.with_local_scope(|this| {
            this.bind_pattern(pattern, None);
            if let Some(guard) = guard {
                this.visit_condition(guard);
            }
            this.visit_expr(&arm.body);
        });
    }

    fn visit_expr_if(&mut self, expr: &'ast syn::ExprIf) {
        self.with_local_scope(|this| {
            this.visit_condition(&expr.cond);
            this.visit_block(&expr.then_branch);
        });
        if let Some((_, branch)) = &expr.else_branch {
            self.visit_expr(branch);
        }
    }

    fn visit_expr_while(&mut self, expr: &'ast syn::ExprWhile) {
        self.with_local_scope(|this| {
            this.visit_condition(&expr.cond);
            this.visit_block(&expr.body);
        });
    }

    fn visit_expr_for_loop(&mut self, expr: &'ast syn::ExprForLoop) {
        self.visit_pat(&expr.pat);
        self.visit_expr(&expr.expr);
        self.with_local_scope(|this| {
            this.bind_pattern(&expr.pat, None);
            this.visit_block(&expr.body);
        });
    }

    fn visit_item_use(&mut self, _: &'ast syn::ItemUse) {}

    fn visit_item_extern_crate(&mut self, _: &'ast syn::ItemExternCrate) {}

    fn visit_attribute(&mut self, _: &'ast syn::Attribute) {}

    fn visit_path(&mut self, path: &'ast syn::Path) {
        if let Some(target) = self.path_target(path) {
            self.record(target);
        }
        visit::visit_path(self, path);
    }

    fn visit_type_path(&mut self, path: &'ast syn::TypePath) {
        self.with_namespace(Namespace::Type, |this| visit::visit_type_path(this, path));
    }

    fn visit_trait_bound(&mut self, bound: &'ast syn::TraitBound) {
        self.with_namespace(Namespace::Type, |this| {
            visit::visit_trait_bound(this, bound)
        });
    }

    fn visit_expr_path(&mut self, path: &'ast syn::ExprPath) {
        self.with_namespace(Namespace::Value, |this| visit::visit_expr_path(this, path));
    }

    fn visit_macro(&mut self, item: &'ast syn::Macro) {
        self.with_namespace(Namespace::Macro, |this| visit::visit_macro(this, item));
        let Some(count) = self.resolver.macro_operands(self.scope, &item.path) else {
            return;
        };
        let Ok(args) = item
            .parse_body_with(syn::punctuated::Punctuated::<Expr, syn::Token![,]>::parse_terminated)
        else {
            return;
        };
        if args.len() < count {
            return;
        }
        for mut arg in args.into_iter().take(count) {
            prune_expr(&mut arg, self.cfg);
            self.visit_expr(&arg);
        }
    }

    fn visit_item_macro(&mut self, item: &'ast syn::ItemMacro) {
        if item.ident.is_none() {
            visit::visit_item_macro(self, item);
        }
    }

    fn visit_expr_method_call(&mut self, call: &'ast syn::ExprMethodCall) {
        if let Some(receiver) = self.infer(&call.receiver) {
            self.record(receiver);
        }
        visit::visit_expr_method_call(self, call);
    }
}

pub(crate) fn analyze(
    crates: &[CrateInput<'_>],
    thresholds: &EvaluationThresholds,
    unqualified_external: &HashSet<String>,
    host: Option<&Host>,
    diagrams: Option<&mut [DiagramDetails]>,
) -> Vec<CrateDetail> {
    // Cargo target parsing already prunes feature conditions for each package.
    let cfg = &Cfg {
        features: None,
        host,
    };
    let (mut index, roots) = Index::build(crates, cfg);
    if !unqualified_external.is_empty() {
        let scope = index.scopes.len();
        index.scopes.push(Scope {
            package: crates.len(),
            root: scope,
            module: scope,
            ..Scope::default()
        });
        for name in unqualified_external {
            let id = index.add_symbol(scope, name.clone(), Kind::Class(ClassKind::Struct));
            index.unqualified_external.insert(name.clone(), id);
        }
    }

    let mut hints = TypeHints::default();
    for (input, roots) in crates.iter().zip(&roots) {
        for (target, &scope) in input.targets.iter().zip(roots) {
            let mut visitor = HintCollector {
                resolver: Resolver(&index),
                hints: &mut hints,
                scope,
                cfg,
            };
            for file in &target.files {
                if cfg.active(&file.attrs) {
                    visitor.visit_file(file);
                }
            }
        }
    }

    let mut edges = HashSet::new();
    let mut implementations = HashSet::new();
    for (input, roots) in crates.iter().zip(&roots) {
        for (target, &scope) in input.targets.iter().zip(roots) {
            let mut visitor = References {
                resolver: Resolver(&index),
                hints: &hints,
                edges: &mut edges,
                implementations: &mut implementations,
                scope,
                cfg,
                owner: None,
                namespace: Namespace::Any,
                generic_types: HashMap::new(),
                locals: Vec::new(),
            };
            for file in &target.files {
                if cfg.active(&file.attrs) {
                    visitor.visit_file(file);
                }
            }
        }
    }
    summarize(
        crates,
        thresholds,
        &index,
        &roots,
        &edges,
        &implementations,
        diagrams,
    )
}

type InternalEdges = BTreeMap<String, BTreeSet<String>>;
type ExternalEdges = BTreeMap<String, BTreeMap<String, BTreeSet<String>>>;

#[derive(Default)]
struct PackageSummary {
    classes: Vec<ClassInfo>,
    n: usize,
    r: usize,
    traits: usize,
    incoming: IncomingCounts,
    afferent: HashSet<SymbolId>,
    efferent: HashSet<SymbolId>,
    internal: InternalEdges,
    internal_reverse: InternalEdges,
    external: ExternalEdges,
    external_reverse: ExternalEdges,
}

impl PackageSummary {
    fn detail(mut self, kind: CrateKind, thresholds: &EvaluationThresholds) -> CrateDetail {
        self.classes.sort_by(|a, b| a.name.cmp(&b.name));
        let metrics = Metrics::from_counts(
            self.n,
            self.r,
            self.afferent.len(),
            self.efferent.len(),
            self.traits,
            self.incoming,
            thresholds.abstraction.measure,
        );
        let evaluation = evaluate_metrics_with(&metrics, thresholds);
        let internal = |edges: InternalEdges| {
            edges
                .into_iter()
                .map(|(key, values)| (key, values.into_iter().collect()))
                .collect()
        };
        let external = |edges: ExternalEdges| {
            edges
                .into_iter()
                .map(|(key, edges)| (key, internal(edges)))
                .collect()
        };
        CrateDetail {
            kind,
            metrics,
            evaluation,
            classes: self.classes,
            internal_depends_on: internal(self.internal),
            internal_depended_by: internal(self.internal_reverse),
            external_depends_on: external(self.external),
            external_depended_by: external(self.external_reverse),
        }
    }
}

fn summarize(
    crates: &[CrateInput<'_>],
    thresholds: &EvaluationThresholds,
    index: &Index,
    roots: &[Vec<ScopeId>],
    edges: &HashSet<(SymbolId, SymbolId)>,
    implementations: &HashSet<(SymbolId, SymbolId)>,
    mut diagrams: Option<&mut [DiagramDetails]>,
) -> Vec<CrateDetail> {
    let mut summaries: Vec<_> = crates.iter().map(|_| PackageSummary::default()).collect();
    let names = index.paths(crates, roots);

    for (id, symbol) in index.symbols.iter().enumerate() {
        let package = index.package(id);
        let Some(summary) = summaries.get_mut(package) else {
            continue;
        };
        if let Some(diagrams) = &mut diagrams {
            let path = index.module_path(symbol, &crates[package], &roots[package]);
            if !path.is_empty() {
                diagrams[package].modules.insert(names[id].clone(), path);
            }
        }
        if let Kind::Class(kind) = symbol.kind {
            summary.classes.push(ClassInfo {
                name: names[id].clone(),
                kind,
            });
            summary.n += usize::from(symbol.kind.counts_as_class());
            summary.traits += usize::from(matches!(kind, ClassKind::Trait));
        }
    }

    for &(source, target) in edges.union(implementations) {
        let from = index.package(source);
        let to = index.package(target);
        let class_edge = index.symbols[source].kind.counts_as_class()
            && index.symbols[target].kind.counts_as_class();
        if from == to {
            let summary = &mut summaries[from];
            summary.r += usize::from(class_edge);
            summary
                .internal
                .entry(names[source].clone())
                .or_default()
                .insert(names[target].clone());
            summary
                .internal_reverse
                .entry(names[target].clone())
                .or_default()
                .insert(names[source].clone());
        } else {
            if class_edge {
                summaries[from].efferent.insert(source);
                if let Some(target_summary) = summaries.get_mut(to) {
                    target_summary.afferent.insert(source);
                    target_summary.incoming.all += 1;
                    target_summary.incoming.on_traits += usize::from(matches!(
                        index.symbols[target].kind,
                        Kind::Class(ClassKind::Trait)
                    ));
                }
            }
            if let Some(input) = crates.get(to) {
                summaries[from]
                    .external
                    .entry(names[source].clone())
                    .or_default()
                    .entry(input.name.clone())
                    .or_default()
                    .insert(names[target].clone());
                summaries[to]
                    .external_reverse
                    .entry(names[target].clone())
                    .or_default()
                    .entry(crates[from].name.clone())
                    .or_default()
                    .insert(names[source].clone());
            }
        }
    }

    if let Some(diagrams) = diagrams {
        for &(source, target) in implementations {
            let from = index.package(source);
            let to = index.package(target);
            diagrams[from]
                .trait_implementations
                .entry(names[source].clone())
                .or_default()
                .push(TraitImplementation {
                    package: crates[to].name.clone(),
                    symbol: names[target].clone(),
                    also_referenced: edges.contains(&(source, target)),
                });
        }
    }

    summaries
        .into_iter()
        .zip(crates)
        .map(|(summary, input)| summary.detail(input.kind, thresholds))
        .collect()
}

fn ast_input<'a>(
    name: &str,
    files: &'a [File],
    dependencies: HashMap<String, usize>,
) -> CrateInput<'a> {
    CrateInput {
        name: name.to_string(),
        kind: CrateKind::Workspace,
        targets: vec![TargetInput {
            name: name.to_string(),
            files: files.iter().collect(),
        }],
        library: Some(0),
        dependencies,
        anyhow_aliases: Vec::new(),
    }
}

pub(crate) fn definitions(files: &[File]) -> HashMap<String, ClassKind> {
    let inputs = [ast_input("", files, HashMap::new())];
    let (index, roots) = Index::build(&inputs, &Cfg::default());
    let names = index.paths(&inputs, &roots);
    index
        .symbols
        .into_iter()
        .zip(names)
        .filter_map(|(symbol, name)| match symbol.kind {
            Kind::Class(kind) => Some((name, kind)),
            _ => None,
        })
        .collect()
}

pub(crate) fn legacy<'a>(
    crates: impl IntoIterator<Item = (&'a str, &'a [File])>,
    external: &HashSet<String>,
    thresholds: &EvaluationThresholds,
) -> HashMap<String, CrateDetail> {
    let crates: Vec<_> = crates.into_iter().collect();
    let packages: HashMap<_, _> = crates
        .iter()
        .enumerate()
        .map(|(index, (name, _))| (name.to_string(), index))
        .collect();
    let inputs: Vec<_> = crates
        .iter()
        .map(|&(name, files)| ast_input(name, files, packages.clone()))
        .collect();
    let details = analyze(&inputs, thresholds, external, None, None);
    crates
        .into_iter()
        .map(|(name, _)| name.to_string())
        .zip(details)
        .collect()
}
