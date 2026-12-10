mod syntax;

use cargo_metadata::{DependencyKind, Edition, NodeDep, Package, Target};
use std::collections::{HashMap, HashSet};
use std::io::{self, ErrorKind};
use std::path::{Path, PathBuf};
use syn::parse::Parser;
use syn::punctuated::Punctuated;
use syn::visit_mut::{self, VisitMut};
use syn::{Attribute, Expr, File, Item, Lit, Meta, Token};

/// The Rust compiler host and its built-in cfg values.
#[derive(Default)]
pub struct Host {
    triple: Option<String>,
    flags: HashSet<String>,
    values: HashMap<String, HashSet<String>>,
}

impl Host {
    /// Read the host tuple and cfg values from `RUSTC` or `rustc`.
    pub fn detect() -> Self {
        let rustc = std::env::var_os("RUSTC").unwrap_or_else(|| "rustc".into());
        let output = std::process::Command::new(rustc)
            .args(["--print", "host-tuple", "--print", "cfg"])
            .output();
        let Ok(output) = output else {
            return Self::default();
        };
        if !output.status.success() {
            return Self::default();
        }
        let text = String::from_utf8_lossy(&output.stdout);
        let mut lines = text.lines();
        let triple = lines
            .next()
            .filter(|line| !line.is_empty())
            .map(str::to_owned);
        let mut flags = HashSet::new();
        let mut values = HashMap::<_, HashSet<_>>::new();
        for line in lines {
            if let Some((key, value)) = line.split_once('=') {
                values
                    .entry(key.to_owned())
                    .or_default()
                    .insert(value.trim_matches('"').to_owned());
            } else {
                flags.insert(line.to_owned());
            }
        }
        Self {
            triple,
            flags,
            values,
        }
    }

    /// The compiler's host tuple when detection succeeded.
    pub fn triple(&self) -> Option<&str> {
        self.triple.as_deref()
    }

    /// The compiler host in `os/architecture` form, from its built-in cfg values.
    pub fn platform(&self) -> Option<String> {
        self.triple()?;
        let os = self.values.get("target_os")?.iter().next()?;
        let arch = self.values.get("target_arch")?.iter().next()?;
        Some(format!("{os}/{arch}"))
    }

    /// Whether a resolved Cargo dependency is normal and applicable to this host.
    pub fn includes_normal_dependency(&self, dep: &NodeDep) -> bool {
        dep.dep_kinds.iter().any(|kind| {
            kind.kind == DependencyKind::Normal
                && kind
                    .target
                    .as_ref()
                    .is_none_or(|platform| self.matches(&platform.to_string()))
        })
    }

    pub(crate) fn matches(&self, platform: &str) -> bool {
        if let Some(cfg) = platform
            .strip_prefix("cfg(")
            .and_then(|cfg| cfg.strip_suffix(')'))
        {
            syn::parse_str(cfg).ok().is_none_or(|cfg| {
                Cfg {
                    features: None,
                    host: Some(self),
                }
                .predicate(&cfg)
                    != Some(false)
            })
        } else {
            self.triple().is_none_or(|triple| triple == platform)
        }
    }
}

#[derive(Default)]
pub(crate) struct Cfg<'a> {
    pub(crate) features: Option<HashSet<String>>,
    pub(crate) host: Option<&'a Host>,
}

impl Cfg<'_> {
    fn predicate(&self, meta: &Meta) -> Option<bool> {
        match meta {
            Meta::Path(path) if path.is_ident("test") || path.is_ident("doctest") => Some(false),
            Meta::Path(path) if path.is_ident("unix") || path.is_ident("windows") => {
                let flag = path.get_ident()?.to_string();
                Some(match self.host.filter(|host| host.triple().is_some()) {
                    Some(host) => host.flags.contains(&flag),
                    None => (flag == "unix" && cfg!(unix)) || (flag == "windows" && cfg!(windows)),
                })
            }
            Meta::NameValue(value) => {
                let Expr::Lit(value_expr) = &value.value else {
                    return None;
                };
                let Lit::Str(value_expr) = &value_expr.lit else {
                    return None;
                };
                let arg = value_expr.value();
                let key = value.path.get_ident()?.to_string();
                if key == "feature" {
                    return self
                        .features
                        .as_ref()
                        .map(|features| features.contains(&arg));
                }
                if let Some(host) = self.host.filter(|host| host.triple().is_some()) {
                    return host.values.get(&key).map(|values| values.contains(&arg));
                }
                match key.as_str() {
                    "target_arch" => Some(arg == std::env::consts::ARCH),
                    "target_os" => Some(arg == std::env::consts::OS),
                    "target_family" => Some(arg == std::env::consts::FAMILY),
                    "target_endian" => Some(
                        (arg == "little" && cfg!(target_endian = "little"))
                            || (arg == "big" && cfg!(target_endian = "big")),
                    ),
                    "target_pointer_width" => {
                        arg.parse::<u32>().ok().map(|bits| usize::BITS == bits)
                    }
                    _ => None,
                }
            }
            Meta::List(list) => {
                let args = meta_args(list)?;
                let mut values = args.iter().map(|arg| self.predicate(arg));
                if list.path.is_ident("not") && args.len() == 1 {
                    values.next().flatten().map(|value| !value)
                } else if list.path.is_ident("any") {
                    combine(values, true)
                } else if list.path.is_ident("all") {
                    combine(values, false)
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    pub(crate) fn active(&self, attrs: &[Attribute]) -> bool {
        self.active_metas(attrs.iter().map(|attr| &attr.meta))
    }

    fn active_metas<'a>(&self, metas: impl IntoIterator<Item = &'a Meta>) -> bool {
        metas.into_iter().all(|meta| {
            if meta.path().is_ident("test") {
                return false;
            }
            if let Meta::List(list) = meta {
                if list.path.is_ident("cfg") {
                    return list
                        .parse_args::<Meta>()
                        .ok()
                        .and_then(|predicate| self.predicate(&predicate))
                        != Some(false);
                }
                if list.path.is_ident("cfg_attr") {
                    if let Some(args) = meta_args(list) {
                        let mut args = args.iter();
                        if args.next().and_then(|predicate| self.predicate(predicate)) == Some(true)
                        {
                            return self.active_metas(args);
                        }
                    }
                }
            }
            true
        })
    }

    fn has_unknown_predicate(&self, attrs: &[Attribute]) -> bool {
        attrs.iter().any(|attr| {
            if attr.path().is_ident("cfg") {
                attr.parse_args::<Meta>()
                    .is_ok_and(|meta| self.predicate(&meta).is_none())
            } else {
                false
            }
        })
    }

    fn path_attr(&self, attrs: &[Attribute]) -> Option<PathBuf> {
        self.path_meta(attrs.iter().map(|attr| &attr.meta))
    }

    fn path_meta<'a>(&self, metas: impl IntoIterator<Item = &'a Meta>) -> Option<PathBuf> {
        metas.into_iter().find_map(|meta| match meta {
            Meta::NameValue(value) if value.path.is_ident("path") => match &value.value {
                Expr::Lit(expr) => match &expr.lit {
                    Lit::Str(path) => Some(path.value().into()),
                    _ => None,
                },
                _ => None,
            },
            Meta::List(list) if list.path.is_ident("cfg_attr") => {
                let args = meta_args(list)?;
                let mut args = args.iter();
                (self.predicate(args.next()?) == Some(true))
                    .then(|| self.path_meta(args))
                    .flatten()
            }
            _ => None,
        })
    }
}

fn combine(values: impl Iterator<Item = Option<bool>>, decisive: bool) -> Option<bool> {
    let mut result = Some(!decisive);
    for value in values {
        match value {
            Some(value) if value == decisive => return Some(decisive),
            None => result = None,
            _ => {}
        }
    }
    result
}

fn meta_args(list: &syn::MetaList) -> Option<Punctuated<Meta, Token![,]>> {
    Punctuated::<Meta, Token![,]>::parse_terminated
        .parse2(list.tokens.clone())
        .ok()
}

pub(crate) fn is_library(target: &Target) -> bool {
    target.is_lib()
        || target.is_proc_macro()
        || target.is_rlib()
        || target.is_dylib()
        || target.is_cdylib()
        || target.is_staticlib()
}

pub(crate) fn primary_target(package: &Package) -> Option<&Target> {
    package
        .targets
        .iter()
        .find(|target| is_library(target))
        .or_else(|| package.targets.iter().find(|target| target.is_bin()))
}

pub(crate) fn default_features(package: &Package) -> HashSet<String> {
    let mut features = HashSet::new();
    if package.features.contains_key("default") {
        enable_features(package, &mut features, ["default"]);
    }
    features
}

pub(crate) fn enable_features<'a>(
    package: &Package,
    features: &mut HashSet<String>,
    requested: impl IntoIterator<Item = &'a str>,
) {
    let mut pending: Vec<_> = requested.into_iter().collect();
    while let Some(feature) = pending.pop() {
        if let Some(dependencies) = package.features.get(feature) {
            if features.insert(feature.to_string()) {
                pending.extend(dependencies.iter().map(String::as_str));
            }
        }
    }
}

/// Parse each Cargo library or binary root and resolve its out-of-line modules.
pub fn parse_package(package: &Package) -> Result<Vec<File>, Box<dyn std::error::Error>> {
    let host = Host::detect();
    let cfg = Cfg {
        features: Some(default_features(package)),
        host: Some(&host),
    };
    Ok(parse_targets(package, &cfg)?
        .into_iter()
        .map(|(_, file)| file)
        .collect())
}

pub(crate) fn parse_targets<'a>(
    package: &'a Package,
    cfg: &Cfg,
) -> io::Result<Vec<(&'a Target, File)>> {
    log::info!("reading crate {}", package.name);
    package
        .targets
        .iter()
        .filter(|target| is_library(target) || target.is_bin())
        .filter(|target| {
            target.required_features.iter().all(|feature| {
                cfg.features
                    .as_ref()
                    .is_some_and(|features| features.contains(feature))
            })
        })
        .map(|target| {
            let path = target.src_path.as_std_path();
            let file = ModuleLoader {
                cfg,
                edition: target.edition,
                loading: HashSet::new(),
            }
            .load(path, path.parent().unwrap_or(Path::new(".")))?;
            Ok((target, file))
        })
        .collect()
}

struct ModuleLoader<'a> {
    cfg: &'a Cfg<'a>,
    edition: Edition,
    loading: HashSet<PathBuf>,
}

impl ModuleLoader<'_> {
    fn load(&mut self, path: &Path, module_dir: &Path) -> io::Result<File> {
        let identity = path
            .canonicalize()
            .map_err(|error| file_error(path, error))?;
        if !self.loading.insert(identity.clone()) {
            return Err(io::Error::new(
                ErrorKind::InvalidData,
                format!("recursive module inclusion of {}", path.display()),
            ));
        }
        let file = self.read_file(path, module_dir);
        self.loading.remove(&identity);
        file
    }

    fn read_file(&mut self, path: &Path, module_dir: &Path) -> io::Result<File> {
        log::debug!("parsing {}", path.display());
        let content = std::fs::read_to_string(path).map_err(|error| file_error(path, error))?;
        let mut file = syntax::parse_file(&content, self.edition).map_err(|error| {
            let at = error.span().start();
            io::Error::new(
                ErrorKind::InvalidData,
                format!("{}:{}:{}: {error}", path.display(), at.line, at.column + 1),
            )
        })?;
        if self.cfg.active(&file.attrs) {
            self.modules(
                &mut file.items,
                module_dir,
                path.parent().unwrap_or(module_dir),
            )?;
        } else {
            file.items.clear();
        }
        Ok(file)
    }

    fn modules(
        &mut self,
        items: &mut Vec<Item>,
        module_dir: &Path,
        path_dir: &Path,
    ) -> io::Result<()> {
        items.retain(|item| self.cfg.active(item_attrs(item)));
        for item in items {
            if let Item::Mod(module) = item {
                let name = module.ident.to_string();
                let name = name.strip_prefix("r#").unwrap_or(&name);
                let explicit_path = self.cfg.path_attr(&module.attrs);
                if let Some((_, items)) = &mut module.content {
                    let dir = explicit_path
                        .map_or_else(|| module_dir.join(name), |path| path_dir.join(path));
                    self.modules(items, &dir, &dir)?;
                } else {
                    let child = if let Some(path) = explicit_path {
                        let path = path_dir.join(path);
                        let child_dir = path.parent().unwrap_or(path_dir);
                        self.load(&path, child_dir)
                    } else {
                        module_path(module_dir, name)
                            .and_then(|(path, child_dir)| self.load(&path, &child_dir))
                    };
                    let mut file = match child {
                        Ok(file) => file,
                        Err(error)
                            if error.kind() == ErrorKind::NotFound
                                && self.cfg.has_unknown_predicate(&module.attrs) =>
                        {
                            continue
                        }
                        Err(error) => return Err(error),
                    };
                    module.attrs.append(&mut file.attrs);
                    module.content = Some((Default::default(), file.items));
                    module.semi = None;
                }
            } else {
                PruneCfg(self.cfg).visit_item_mut(item);
            }
        }
        Ok(())
    }
}

fn module_path(dir: &Path, name: &str) -> io::Result<(PathBuf, PathBuf)> {
    let dir_path = dir.join(name);
    let flat = dir.join(format!("{name}.rs"));
    let nested = dir_path.join("mod.rs");
    match (flat.try_exists()?, nested.try_exists()?) {
        (true, false) => Ok((flat, dir_path)),
        (false, true) => Ok((nested, dir_path)),
        (true, true) => Err(io::Error::new(
            ErrorKind::InvalidData,
            format!(
                "module {name} has both {} and {}",
                flat.display(),
                nested.display()
            ),
        )),
        (false, false) => Err(io::Error::new(
            ErrorKind::NotFound,
            format!(
                "module {name} needs {} or {}",
                flat.display(),
                nested.display()
            ),
        )),
    }
}

fn file_error(path: &Path, error: io::Error) -> io::Error {
    io::Error::new(error.kind(), format!("{}: {error}", path.display()))
}

pub(crate) fn item_attrs(item: &Item) -> &[Attribute] {
    match item {
        Item::Const(item) => &item.attrs,
        Item::Enum(item) => &item.attrs,
        Item::ExternCrate(item) => &item.attrs,
        Item::Fn(item) => &item.attrs,
        Item::ForeignMod(item) => &item.attrs,
        Item::Impl(item) => &item.attrs,
        Item::Macro(item) => &item.attrs,
        Item::Mod(item) => &item.attrs,
        Item::Static(item) => &item.attrs,
        Item::Struct(item) => &item.attrs,
        Item::Trait(item) => &item.attrs,
        Item::TraitAlias(item) => &item.attrs,
        Item::Type(item) => &item.attrs,
        Item::Union(item) => &item.attrs,
        Item::Use(item) => &item.attrs,
        _ => &[],
    }
}

struct PruneCfg<'a>(&'a Cfg<'a>);

pub(crate) fn prune_expr(expr: &mut syn::Expr, cfg: &Cfg<'_>) {
    PruneCfg(cfg).visit_expr_mut(expr);
}

impl VisitMut for PruneCfg<'_> {
    fn visit_item_impl_mut(&mut self, item: &mut syn::ItemImpl) {
        item.items.retain(|member| {
            self.0.active(match member {
                syn::ImplItem::Const(item) => &item.attrs,
                syn::ImplItem::Fn(item) => &item.attrs,
                syn::ImplItem::Type(item) => &item.attrs,
                syn::ImplItem::Macro(item) => &item.attrs,
                _ => &[],
            })
        });
        visit_mut::visit_item_impl_mut(self, item);
    }

    fn visit_item_trait_mut(&mut self, item: &mut syn::ItemTrait) {
        item.items.retain(|member| {
            self.0.active(match member {
                syn::TraitItem::Const(item) => &item.attrs,
                syn::TraitItem::Fn(item) => &item.attrs,
                syn::TraitItem::Type(item) => &item.attrs,
                syn::TraitItem::Macro(item) => &item.attrs,
                _ => &[],
            })
        });
        visit_mut::visit_item_trait_mut(self, item);
    }

    fn visit_item_enum_mut(&mut self, item: &mut syn::ItemEnum) {
        item.variants = std::mem::take(&mut item.variants)
            .into_pairs()
            .filter(|pair| self.0.active(&pair.value().attrs))
            .collect();
        visit_mut::visit_item_enum_mut(self, item);
    }

    fn visit_fields_mut(&mut self, fields: &mut syn::Fields) {
        let fields = match fields {
            syn::Fields::Named(fields) => &mut fields.named,
            syn::Fields::Unnamed(fields) => &mut fields.unnamed,
            syn::Fields::Unit => return,
        };
        *fields = std::mem::take(fields)
            .into_pairs()
            .filter(|pair| self.0.active(&pair.value().attrs))
            .collect();
        for field in fields {
            self.visit_field_mut(field);
        }
    }

    fn visit_block_mut(&mut self, block: &mut syn::Block) {
        block.stmts.retain(|stmt| {
            self.0.active(match stmt {
                syn::Stmt::Item(item) => item_attrs(item),
                syn::Stmt::Local(local) => &local.attrs,
                syn::Stmt::Macro(item) => &item.attrs,
                syn::Stmt::Expr(_, _) => &[],
            })
        });
        visit_mut::visit_block_mut(self, block);
    }
}
