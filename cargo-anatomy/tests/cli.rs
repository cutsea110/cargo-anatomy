use assert_cmd::cargo::cargo_bin_cmd;
use std::io::Write;
use std::path::Path;

fn toml_path(path: &Path) -> String {
    path.to_string_lossy().replace('\\', "/")
}

fn create_workspace(crates: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (name, src) in crates {
        std::fs::create_dir_all(dir.path().join(name).join("src")).unwrap();
        std::fs::write(
            dir.path().join(format!("{}/Cargo.toml", name)),
            format!(
                "[package]\nname = \"{}\"\nversion = \"0.1.0\"\nedition = \"2021\"\n",
                name
            ),
        )
        .unwrap();
        std::fs::write(dir.path().join(format!("{}/src/lib.rs", name)), src).unwrap();
    }
    let members = crates
        .iter()
        .map(|(n, _)| format!("\"{}\"", n))
        .collect::<Vec<_>>()
        .join(", ");
    std::fs::write(
        dir.path().join("Cargo.toml"),
        format!("[workspace]\nmembers = [{}]\n", members),
    )
    .unwrap();
    dir
}

fn add_dependency(root: &Path, consumer: &str, dependency: &str) {
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(root.join(consumer).join("Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        "\n[dependencies]\n{dependency} = {{ path = \"../{dependency}\" }}\n"
    )
    .unwrap();
}

#[test]
fn prints_version() {
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("-V");
    let output = cmd.assert().get_output().stdout.clone();
    assert!(!output.is_empty());
}

#[test]
fn prints_help() {
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("-?");
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("Usage:"));
    assert!(s.contains("Ce"));
    assert!(s.contains("Evaluation:"));
}

#[test]
fn uses_package_name() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("foo-bar")).unwrap();
    std::fs::create_dir(dir.path().join("foo-bar/src")).unwrap();
    std::fs::write(
        dir.path().join("foo-bar/Cargo.toml"),
        "[package]\nname = \"foo-bar\"\nversion = \"0.1.0\"\n[lib]\nname = \"foobar\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("foo-bar/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"foo-bar\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("-a").current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("foo-bar"));
}

#[test]
fn outputs_yaml() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("foo-bar")).unwrap();
    std::fs::create_dir(dir.path().join("foo-bar/src")).unwrap();
    std::fs::write(
        dir.path().join("foo-bar/Cargo.toml"),
        "[package]\nname = \"foo-bar\"\nversion = \"0.1.0\"\n[lib]\nname = \"foobar\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("foo-bar/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"foo-bar\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "yaml"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("foo-bar"));
    assert!(s.contains("kind: Workspace"));
    assert!(s.contains("metrics:"));
}

#[test]
fn outputs_dot() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("foo-bar")).unwrap();
    std::fs::create_dir(dir.path().join("foo-bar/src")).unwrap();
    std::fs::write(
        dir.path().join("foo-bar/Cargo.toml"),
        "[package]\nname = \"foo-bar\"\nversion = \"0.1.0\"\n[lib]\nname = \"foo_bar\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("foo-bar/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"foo-bar\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("digraph"));
    assert!(s.contains("foo_bar"));
}

#[test]
fn diagrams_order_nodes_and_edges_to_reduce_crossings() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    // In name order `a -> d` and `b -> c` cross; drawing `d` above `c` avoids it.
    for (name, dependency) in [("a", Some("d")), ("b", Some("c")), ("c", None), ("d", None)] {
        std::fs::create_dir_all(root.join(name).join("src")).unwrap();
        let (dependencies, source) = match dependency {
            Some(dependency) => (
                format!("[dependencies]\n{dependency} = {{ path = \"../{dependency}\" }}\n"),
                format!("pub struct Local;\npub fn run(_: {dependency}::Item) {{}}\n"),
            ),
            None => (String::new(), "pub struct Item;\n".to_string()),
        };
        std::fs::write(
            root.join(name).join("Cargo.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n{dependencies}"),
        )
        .unwrap();
        std::fs::write(root.join(name).join("src/lib.rs"), source).unwrap();
    }
    std::fs::write(
        root.join("Cargo.toml"),
        "[workspace]\nmembers = [\"a\", \"b\", \"c\", \"d\"]\n",
    )
    .unwrap();

    for (args, edges) in [
        (
            &["-a", "-o", "mermaid"][..],
            ["a --|1|--> d", "b --|1|--> c"],
        ),
        (
            &["--graph=symbols", "-o", "mermaid"][..],
            [r#"a -->|"1"| d"#, r#"b -->|"1"| c"#],
        ),
        (
            &["--graph=cargo", "-o", "mermaid"][..],
            ["a --> d", "b --> c"],
        ),
        (&["-a", "-o", "dot"][..], [r#""a" -> "d""#, r#""b" -> "c""#]),
    ] {
        let mut cmd = cargo_bin_cmd!("cargo-anatomy");
        cmd.args(args).current_dir(root);
        let out = cmd.assert().success().get_output().stdout.clone();
        let out = String::from_utf8(out).unwrap();
        let at = |needle: &str| {
            out.find(needle)
                .unwrap_or_else(|| panic!("missing {needle} in {out}"))
        };
        let node = |name: &str| {
            if out.contains("digraph") {
                at(&format!("\"{name}\" ["))
            } else {
                at(&format!("    {name}["))
            }
        };
        assert!(node("a") < node("b"), "{out}");
        assert!(node("b") < node("d"), "{out}");
        assert!(node("d") < node("c"), "{out}");
        assert!(at(edges[0]) < at(edges[1]), "{out}");
    }
}

#[test]
fn outputs_mermaid() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("foo-bar")).unwrap();
    std::fs::create_dir(dir.path().join("foo-bar/src")).unwrap();
    std::fs::write(
        dir.path().join("foo-bar/Cargo.toml"),
        "[package]\nname = \"foo-bar\"\nversion = \"0.1.0\"\n[lib]\nname = \"foo_bar\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("foo-bar/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"foo-bar\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "mermaid"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("graph LR"));
    assert!(s.contains("foo_bar"));
}

#[test]
fn mermaid_uses_html_newlines() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("pkg")).unwrap();
    std::fs::create_dir(dir.path().join("pkg/src")).unwrap();
    std::fs::write(
        dir.path().join("pkg/Cargo.toml"),
        "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("pkg/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"pkg\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "mermaid"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("<br/>n="));
}

#[test]
fn custom_lib_path() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("foo/app")).unwrap();
    std::fs::write(
        dir.path().join("foo/Cargo.toml"),
        "[package]\nname = \"foo\"\nversion = \"0.1.0\"\n[lib]\npath = \"app/lib.rs\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("foo/app/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"foo\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("-a").current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("foo"));
}

#[test]
fn manifest_path_option() {
    let dir = create_workspace(&[("pkg", "pub struct S;\n")]);
    let outside = tempfile::tempdir().unwrap();
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("--manifest-path")
        .arg(dir.path().join("Cargo.toml"))
        .current_dir(outside.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("pkg"));
}

#[test]
fn manifest_path_requires_workspace_root_for_workspace_deps() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("pkg/src")).unwrap();
    std::fs::write(
        dir.path().join("pkg/Cargo.toml"),
        "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n[dependencies]\nanyhow = { workspace = true }\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("pkg/src/lib.rs"), "pub struct S;\n").unwrap();

    let outside = tempfile::tempdir().unwrap();
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("--manifest-path")
        .arg(dir.path().join("pkg/Cargo.toml"))
        .current_dir(outside.path());
    let assert = cmd.assert().failure();
    let err = String::from_utf8_lossy(&assert.get_output().stderr);
    assert!(err.contains("workspace root"));
}

#[test]
fn include_external_crate() {
    let dir = tempfile::tempdir().unwrap();
    // external crate outside of workspace
    let external = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(external.path().join("src")).unwrap();
    std::fs::write(
        external.path().join("Cargo.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(external.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();

    std::fs::create_dir(dir.path().join("app")).unwrap();
    std::fs::create_dir(dir.path().join("app/src")).unwrap();
    std::fs::write(
        dir.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"{}\" }}\n",
            toml_path(external.path())
        ),
    )
    .unwrap();
    std::fs::write(
        dir.path().join("app/src/lib.rs"),
        "use dep::Dep; pub struct App { d: Dep }\n",
    )
    .unwrap();

    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"app\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-x"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let obj = v.as_object().unwrap();
    assert!(obj["meta"]["cargo-anatomy"]["target"].is_string());
    let arr = obj.get("crates").unwrap().as_array().unwrap();
    let mut map = std::collections::HashMap::new();
    for item in arr {
        let pkg = item["crate_name"].as_str().unwrap();
        map.insert(pkg, item);
    }
    let app = map.get("app").unwrap();
    let dep = map.get("dep").unwrap();
    assert_eq!(app["details"]["kind"], "Workspace");
    assert_eq!(dep["details"]["kind"], "External");
    assert_eq!(app["metrics"]["ce"].as_u64().unwrap(), 1);
    assert_eq!(dep["metrics"]["ca"].as_u64().unwrap(), 1);
    assert_eq!(dep["metrics"]["ce"].as_u64().unwrap(), 0);
    assert_eq!(
        app["details"]["external_depends_on"]["App"]["dep"]
            .as_array()
            .unwrap()[0]
            .as_str()
            .unwrap(),
        "Dep"
    );
}

#[test]
fn dot_show_types_external_crate() {
    let dir = tempfile::tempdir().unwrap();
    // external crate outside of workspace
    let external = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(external.path().join("src")).unwrap();
    std::fs::write(
        external.path().join("Cargo.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(external.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();

    std::fs::create_dir(dir.path().join("app")).unwrap();
    std::fs::create_dir(dir.path().join("app/src")).unwrap();
    std::fs::write(
        dir.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"{}\" }}\n",
            toml_path(external.path())
        ),
    )
    .unwrap();
    std::fs::write(
        dir.path().join("app/src/lib.rs"),
        "use dep::Dep; pub struct App(pub Dep);\n",
    )
    .unwrap();

    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"app\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot", "--show-types-crates", "app,dep", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph cluster_app"));
    assert!(s.contains("subgraph cluster_dep"));
    assert!(s.contains("\"app_App\""));
    assert!(s.contains("\"dep_Dep\""));
    assert!(s.contains("\"app_App\" -> \"dep_Dep\""));
}

/// The expanded diagram distinguishes implementing a port from referring to it.
#[test]
fn expanded_edges_distinguish_trait_implementations_and_references() {
    let dir = create_workspace(&[
        ("api", "pub trait Port<T> {} pub struct Payload;"),
        (
            "app",
            r#"
            use api::{Payload, Port as BackendPort};

            trait LocalPort {}
            struct Adapter;
            impl LocalPort for Adapter {}
            impl BackendPort<Payload> for Adapter {}

            struct Service(Box<dyn BackendPort<Payload>>);

            struct Both(Box<dyn BackendPort<Payload>>);
            impl BackendPort<Payload> for Both {}
            "#,
        ),
    ]);
    add_dependency(dir.path(), "app", "api");

    let render = |args: &[&str]| {
        let stdout = cargo_bin_cmd!("cargo-anatomy")
            .args(args)
            .current_dir(dir.path())
            .assert()
            .success()
            .get_output()
            .stdout
            .clone();
        String::from_utf8(stdout).unwrap()
    };

    let mermaid = render(&["-a", "-o", "mermaid", "--show-types-crates", "app,api"]);
    for edge in [
        "app_Adapter -. impl .-> app_LocalPort",
        "app_Adapter -. impl .-> api_Port",
        "app_Adapter --> api_Payload",
        "app_Service --> api_Port",
        "app_Both -. impl + ref .-> api_Port",
    ] {
        assert!(mermaid.lines().any(|line| line.trim() == edge), "{mermaid}");
    }

    let collapsed = render(&[
        "--graph=symbols",
        "-o",
        "mermaid",
        "--show-types-crates",
        "api",
    ]);
    assert!(
        collapsed.contains("app -. impl + ref .-> api_Port"),
        "{collapsed}"
    );

    let dot = render(&["-a", "-o", "dot", "--show-types-crates", "app,api"]);
    assert!(
        dot.contains(r#""app_Adapter" -> "api_Port" [style=dashed, label="impl"]"#),
        "{dot}"
    );
    assert!(dot.contains(r#""app_Service" -> "api_Port";"#), "{dot}");
}

#[test]
fn mermaid_show_types_external_crate() {
    let dir = tempfile::tempdir().unwrap();
    // external crate outside of workspace
    let external = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(external.path().join("src")).unwrap();
    std::fs::write(
        external.path().join("Cargo.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(external.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();

    std::fs::create_dir(dir.path().join("app")).unwrap();
    std::fs::create_dir(dir.path().join("app/src")).unwrap();
    std::fs::write(
        dir.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"{}\" }}\n",
            toml_path(external.path())
        ),
    )
    .unwrap();
    std::fs::write(
        dir.path().join("app/src/lib.rs"),
        "use dep::Dep; pub struct App(pub Dep);\n",
    )
    .unwrap();

    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"app\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "mermaid",
        "--show-types-crates",
        "app,dep",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph app"));
    assert!(s.contains("subgraph dep"));
    assert!(s.contains("app_App"));
    assert!(s.contains("dep_Dep"));
    assert!(s.contains("app_App --> dep_Dep"));
}

#[test]
fn includes_evaluation_labels() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("pkg")).unwrap();
    std::fs::create_dir(dir.path().join("pkg/src")).unwrap();
    std::fs::write(
        dir.path().join("pkg/Cargo.toml"),
        "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("pkg/src/lib.rs"), "pub struct Foo;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"pkg\"]\n",
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let obj = v.as_object().unwrap();
    assert!(obj["meta"]["cargo-anatomy"]["target"].is_string());
    let arr = obj.get("crates").unwrap().as_array().unwrap();
    let entry = &arr[0];
    assert!(entry.get("evaluation").is_some());
    assert!(entry["evaluation"].get("a").is_some());
}

#[test]
fn dot_edge_couples() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1(pub crate_b::Y2);\npub struct Z1;\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/src/lib.rs"),
        "pub struct X2;\npub struct Y2;\npub struct Z2;\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("\"crate_a\" -> \"crate_b\" [taillabel=\"2\"]"));
}

#[test]
fn dot_edge_unique_counts() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_a/src/lib.rs"), "pub struct A;\n").unwrap();
    std::fs::write(
        dir.path().join("crate_b/src/lib.rs"),
        "use crate_a::A; pub struct B { a1: A, a2: A }\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_b", "crate_a");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("\"crate_b\" -> \"crate_a\" [taillabel=\"1\"]"));
}

#[test]
fn dot_without_a_has_no_edge_labels() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("b/src")).unwrap();
    std::fs::write(
        dir.path().join("a/Cargo.toml"),
        "[package]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("b/Cargo.toml"),
        "[package]\nname = \"b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("a/src/lib.rs"), "pub struct A(pub b::B);\n").unwrap();
    std::fs::write(dir.path().join("b/src/lib.rs"), "pub struct B;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"a\", \"b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "a", "b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-o", "dot"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(!s.contains("->"));
}

#[test]
fn mermaid_edge_couples() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1(pub crate_b::Y2);\npub struct Z1;\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/src/lib.rs"),
        "pub struct X2;\npub struct Y2;\npub struct Z2;\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "mermaid"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("crate_a --|2|--> crate_b"));
}

#[test]
fn counts_known_macro_operands_as_source_references() {
    let ws = create_workspace(&[
        (
            "app",
            r#"
            use errors::ensure as guard;

            pub struct Adapter;
            impl Adapter {
                pub fn set() { guard!(checks::condition()); }
            }

            pub fn compare() {
                assert_eq!(checks::left(), checks::right());
            }

            pub fn check() {
                errors::ensure!({
                    let valid = checks::condition();
                    valid
                });
            }

            pub fn quoted() -> &'static str {
                stringify!(checks::ignored())
            }

            mod custom {
                macro_rules! assert {
                    ($($args:tt)*) => {};
                }
                pub mod nested {
                    pub fn shadowed() { assert!(checks::ignored()); }
                }
            }

            mod shadowed {
                mod errors {
                    macro_rules! ensure {
                        ($($args:tt)*) => {};
                    }
                    pub(super) use ensure;
                }
                pub fn call() { errors::ensure!(checks::ignored()); }
            }

            pub fn block_local() {
                guard!({
                    mod checks { pub fn condition() -> bool { true } }
                    checks::condition()
                });
            }
            "#,
        ),
        (
            "checks",
            r#"
            pub fn condition() -> bool { true }
            pub fn left() -> u8 { 1 }
            pub fn right() -> u8 { 1 }
            pub fn ignored() -> bool { true }
            "#,
        ),
        (
            "anyhow",
            r#"
            #[macro_export]
            macro_rules! ensure {
                ($condition:expr) => { if !$condition { return; } };
            }
            "#,
        ),
    ]);
    let root = ws.path();
    std::fs::write(
        root.join("Cargo.toml"),
        r#"[workspace]
members = ["app", "checks"]
exclude = ["anyhow"]
"#,
    )
    .unwrap();
    add_dependency(root, "app", "checks");
    writeln!(
        std::fs::OpenOptions::new()
            .append(true)
            .open(root.join("app/Cargo.toml"))
            .unwrap(),
        r#"errors = {{ package = "anyhow", path = "../anyhow" }}"#,
    )
    .unwrap();

    for args in [&[][..], &["-x"][..]] {
        let report = json_report(root, args);
        let app = find_package(&report, "app");
        let edges = &app["details"]["external_depends_on"];
        for source in ["Adapter", "check"] {
            assert_eq!(edges[source]["checks"], serde_json::json!(["condition"]));
        }
        assert_eq!(
            edges["compare"]["checks"],
            serde_json::json!(["left", "right"])
        );
        for source in ["quoted", "shadowed", "call", "block_local"] {
            assert!(edges[source]["checks"].is_null(), "{edges}");
        }
        assert_eq!(app["metrics"]["ce"], 3);
        assert_eq!(find_package(&report, "checks")["metrics"]["ca"], 3);
    }
}

#[test]
fn compares_cargo_dependencies_with_source_uses() {
    let ws = create_workspace(&[
        (
            "app",
            r#"
            struct ViaFacade(facade::Wire);
            fn main() {
                let _ = (plugin::Fast, plugin::Slow, plugin::Mock);
                let _ = plugin::Fast;
            }
            #[cfg(test)]
            struct TestOnly(dev_only::DevOnly);
            "#,
        ),
        (
            "adapter",
            r#"
            pub struct Fast;
            pub struct Slow;
            pub struct Mock;
            impl iface::Port for Fast {}
            impl iface::Port for Slow {}
            impl iface::Port for Mock {}
            pub fn ping() { iface::ping(); iface::ping(); }
            pub const PING: fn() = iface::ping;
            "#,
        ),
        ("iface", "pub trait Port {} pub fn ping() {}"),
        ("facade", "pub use protocol::Wire;"),
        ("protocol", "pub struct Wire;"),
        ("unused", "pub struct Unused;"),
        ("optional", "pub struct Optional;"),
        ("off_target", "pub struct OffTarget;"),
        ("dev_only", "pub struct DevOnly;"),
        ("build_only", "pub struct BuildOnly;"),
    ]);
    let root = ws.path();
    std::fs::rename(root.join("app/src/lib.rs"), root.join("app/src/main.rs")).unwrap();
    add_dependency(root, "adapter", "iface");
    add_dependency(root, "facade", "protocol");
    let mut app = std::fs::OpenOptions::new()
        .append(true)
        .open(root.join("app/Cargo.toml"))
        .unwrap();
    write!(
        app,
        r#"
        [dependencies]
        plugin = {{ package = "adapter", path = "../adapter" }}
        facade = {{ path = "../facade" }}
        unused = {{ path = "../unused" }}
        optional = {{ path = "../optional", optional = true }}
        [target.'cfg(all())'.dependencies]
        plugin = {{ package = "adapter", path = "../adapter" }}
        [target.'cfg(any())'.dependencies]
        off_target = {{ path = "../off_target" }}
        [dev-dependencies]
        dev_only = {{ path = "../dev_only" }}
        [build-dependencies]
        build_only = {{ path = "../build_only" }}
        "#
    )
    .unwrap();

    let graph = |args: &[&str]| {
        let mut command = cargo_bin_cmd!("cargo-anatomy");
        let result = command
            .args(args)
            .current_dir(root)
            .assert()
            .success()
            .get_output()
            .stdout
            .clone();
        String::from_utf8(result).unwrap()
    };
    let types = graph(&["-a", "-o", "mermaid"]);
    assert!(types.contains("app --|1|--> adapter"), "{types}");
    assert!(types.contains("adapter --|4|--> iface"), "{types}");
    assert!(types.contains("app --|1|--> protocol"), "{types}");
    assert!(!types.contains("--> facade"), "{types}");

    let symbols = graph(&["--graph=symbols", "-o", "mermaid"]);
    assert!(symbols.contains("graph=symbols; target=host"), "{symbols}");
    assert!(
        symbols.contains("scope=workspace; test_targets=false"),
        "{symbols}"
    );
    assert!(symbols.contains(r#"app -->|"1"| adapter"#), "{symbols}");
    assert!(symbols.contains(r#"adapter -->|"5"| iface"#), "{symbols}");
    assert!(symbols.contains(r#"app -->|"1"| protocol"#), "{symbols}");
    for missing in ["facade", "unused", "dev_only"] {
        assert!(
            !symbols
                .lines()
                .any(|line| line.ends_with(&format!("| {missing}"))),
            "{symbols}"
        );
    }

    let expanded = graph(&["--graph=symbols", "-o", "dot", "--show-types-crates", "app"]);
    assert!(
        expanded.contains("\"app_main\" -> \"adapter\""),
        "{expanded}"
    );

    assert!(!root.join("Cargo.lock").exists());
    let cargo = graph(&["--graph=cargo", "-o", "mermaid"]);
    assert_eq!(cargo.matches("app --> adapter").count(), 1, "{cargo}");
    for edge in [
        r#"app -->|"no resolved symbol edge"| facade"#,
        r#"facade -->|"no resolved symbol edge"| protocol"#,
        r#"app -->|"no resolved symbol edge"| unused"#,
    ] {
        assert!(cargo.contains(edge), "missing {edge} in {cargo}");
    }
    for missing in [
        "protocol",
        "optional",
        "off_target",
        "dev_only",
        "build_only",
    ] {
        assert!(
            !cargo
                .lines()
                .any(|line| line.trim_start().starts_with("app -->")
                    && line.ends_with(&format!(" {missing}"))),
            "{cargo}"
        );
    }
    // Each view orders nodes for its own edges, so compare the nodes as sets.
    let nodes = |graph: &str| -> std::collections::BTreeSet<String> {
        graph
            .lines()
            .filter(|line| line.contains("[\""))
            .map(str::to_owned)
            .collect()
    };
    for graph in [symbols, cargo] {
        assert_eq!(nodes(&graph), nodes(&types), "{graph}");
    }
}

#[cfg(unix)]
#[test]
fn uses_the_detected_compiler_host_for_graph_filtering_and_reporting() {
    use std::os::unix::fs::PermissionsExt;

    let ws = create_workspace(&[
        (
            "app",
            r#"
            #[cfg(windows)]
            pub struct Windows(pub family::Windows);
            #[cfg(target_os = "windows")]
            pub struct Platform(pub platform::Windows);
            #[cfg(unix)]
            pub struct Unix(pub unix_only::Unix);
        "#,
        ),
        ("family", "pub struct Windows;"),
        ("platform", "pub struct Windows;"),
        ("unix_only", "pub struct Unix;"),
    ]);
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(ws.path().join("app/Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        r#"
        [target.'cfg(windows)'.dependencies]
        family = {{ path = "../family" }}
        [target.'x86_64-pc-windows-msvc'.dependencies]
        platform = {{ path = "../platform" }}
        [target.'cfg(unix)'.dependencies]
        unix_only = {{ path = "../unix_only" }}
    "#
    )
    .unwrap();

    let rustc = ws.path().join("rustc-wrapper");
    std::fs::write(
        &rustc,
        r#"#!/bin/sh
if [ "$*" = "--print host-tuple --print cfg" ]; then
    printf '%s\n' x86_64-pc-windows-msvc windows 'target_os="windows"' 'target_arch="x86_64"'
else
    exec "${ANATOMY_TEST_RUSTC:-rustc}" "$@"
fi
"#,
    )
    .unwrap();
    std::fs::set_permissions(&rustc, std::fs::Permissions::from_mode(0o755)).unwrap();

    let command = || {
        let mut cmd = cargo_bin_cmd!("cargo-anatomy");
        if let Some(compiler) = std::env::var_os("RUSTC") {
            cmd.env("ANATOMY_TEST_RUSTC", compiler);
        }
        cmd.env("RUSTC", &rustc).current_dir(ws.path());
        cmd
    };
    for (view, family_edge, platform_edge) in [
        ("cargo", "app --> family", "app --> platform"),
        (
            "symbols",
            r#"app -->|"1"| family"#,
            r#"app -->|"1"| platform"#,
        ),
    ] {
        let result = command()
            .args(["--graph", view, "-o", "mermaid"])
            .assert()
            .success();
        let output = String::from_utf8_lossy(&result.get_output().stdout);
        assert!(
            output.contains("target=host x86_64-pc-windows-msvc"),
            "{output}"
        );
        assert!(output.contains(family_edge), "{output}");
        assert!(output.contains(platform_edge), "{output}");
        assert!(
            !output.lines().any(|line| line.ends_with(" unix_only")),
            "{output}"
        );
    }
    for format in ["json", "yaml"] {
        let result = command().args(["-o", format]).assert().success();
        let bytes = &result.get_output().stdout;
        let output: serde_json::Value = if format == "json" {
            serde_json::from_slice(bytes).unwrap()
        } else {
            serde_norway::from_slice(bytes).unwrap()
        };
        assert_eq!(output["meta"]["cargo-anatomy"]["target"], "windows/x86_64");
    }
}

#[test]
fn reports_the_build_platform_when_the_compiler_host_is_unavailable() {
    let ws = create_workspace(&[("app", "pub struct App;")]);
    let platform = format!("{}/{}", std::env::consts::OS, std::env::consts::ARCH);
    let run = |args: &[&str]| {
        let result = cargo_bin_cmd!("cargo-anatomy")
            .args(args)
            .env("RUSTC", ws.path().join("missing-rustc"))
            .current_dir(ws.path())
            .assert()
            .success();
        String::from_utf8(result.get_output().stdout.clone()).unwrap()
    };
    let report: serde_json::Value = serde_json::from_str(&run(&[])).unwrap();
    assert_eq!(report["meta"]["cargo-anatomy"]["target"], platform);
    let symbols = run(&["--graph=symbols", "-o", "mermaid"]);
    assert!(
        symbols.contains(&format!("target=host {platform};")),
        "{symbols}"
    );
}

#[test]
fn rejects_graph_options_that_need_diagrams_or_symbol_nodes() {
    let result = cargo_bin_cmd!("cargo-anatomy")
        .args(["--graph=symbols"])
        .assert()
        .failure();
    assert_contains(&result.get_output().stderr, "require -o dot or -o mermaid");
    let result = cargo_bin_cmd!("cargo-anatomy")
        .args(["--graph=cargo", "-o", "dot", "--show-types-crates-all"])
        .assert()
        .failure();
    assert_contains(&result.get_output().stderr, "displays packages only");
}

#[test]
fn mermaid_show_types() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1;\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "mermaid",
        "--show-types-crates",
        "crate_a,crate_b",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph crate_a"));
    assert!(s.contains("crate_a_X1"));
    assert!(s.contains("crate_b_X2"));
    assert!(s.contains("crate_a_X1 --> crate_b_X2"));
}

#[test]
fn mermaid_show_types_single_crate() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1;\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "mermaid",
        "--show-types-crates",
        "crate_a",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph crate_a"));
    assert!(s.contains("crate_a_X1"));
    assert!(!s.contains("subgraph crate_b"));
    assert!(s.contains("crate_a_X1 --> crate_b"));
}

#[test]
fn mermaid_show_types_functions() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct A<T, E>(T, std::marker::PhantomData<E>);\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/src/lib.rs"),
        r#"
        use crate_a::A;

        pub struct B(A<u8, u8>);

        macro_rules! impl_invoke {
            ($that:expr, $req:expr) => {
                $that.invoke($req)
            };
        }

        impl B {
            fn invoke(&self, _req: ()) -> () { () }
        }

        fn get_foo(b: &B, req: ()) -> () {
            impl_invoke!(b, req)
        }
        "#,
    )
    .unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_b", "crate_a");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "mermaid",
        "--show-types-crates",
        "crate_b",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph crate_b"));
    assert!(s.contains("crate_b_get_foo"));
}

#[test]
fn dot_show_types() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1;\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "dot",
        "--show-types-crates",
        "crate_a,crate_b",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph cluster_crate_a"));
    assert!(s.contains("subgraph cluster_crate_b"));
    assert!(s.contains("\"crate_a_X1\""));
    assert!(s.contains("\"crate_b_X2\""));
    assert!(s.contains("\"crate_a_X1\" -> \"crate_b_X2\""));
}

#[test]
fn dot_show_types_all_flag() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot", "--show-types-crates-all", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph cluster_crate_a"));
    assert!(s.contains("subgraph cluster_crate_b"));
    assert!(s.contains("\"crate_a_X1\""));
    assert!(s.contains("\"crate_b_X2\""));
}

#[test]
fn dot_show_types_all_and_single() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args([
        "-a",
        "-o",
        "dot",
        "--show-types-crates",
        "crate_a",
        "--show-types-crates-all",
        "-x",
    ])
    .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert_eq!(s.matches("subgraph cluster_crate_a").count(), 1);
    assert_eq!(s.matches("subgraph cluster_crate_b").count(), 1);
}

#[test]
fn dot_show_types_single_crate() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\npub struct Y1;\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot", "--show-types-crates", "crate_a", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("subgraph cluster_crate_a"));
    assert!(!s.contains("subgraph cluster_crate_b"));
    assert!(s.contains("\"crate_a_X1\""));
    assert!(!s.contains("\"crate_b_X2\""));
    assert!(s.contains("\"crate_a_X1\" -> \"crate_b\""));
}

#[test]
fn json_show_types() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "--show-types-crates", "crate_a,crate_b", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let arr = v.get("crates").unwrap().as_array().unwrap();
    let mut map = std::collections::HashMap::new();
    for item in arr {
        let pkg = item["crate_name"].as_str().unwrap();
        map.insert(pkg, item);
    }
    let a = map.get("crate_a").unwrap();
    let b = map.get("crate_b").unwrap();
    assert_eq!(a["details"]["classes"][0]["name"], "X1");
    assert_eq!(b["details"]["classes"][0]["name"], "X2");
}

#[test]
fn json_show_types_single_crate() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("crate_a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("crate_b/src")).unwrap();
    std::fs::write(
        dir.path().join("crate_a/Cargo.toml"),
        "[package]\nname = \"crate_a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_b/Cargo.toml"),
        "[package]\nname = \"crate_b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("crate_a/src/lib.rs"),
        "pub struct X1(pub crate_b::X2);\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("crate_b/src/lib.rs"), "pub struct X2;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crate_a\", \"crate_b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "crate_a", "crate_b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "--show-types-crates", "crate_a", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let arr = v.get("crates").unwrap().as_array().unwrap();
    let mut map = std::collections::HashMap::new();
    for item in arr {
        let pkg = item["crate_name"].as_str().unwrap();
        map.insert(pkg, item);
    }
    let a = map.get("crate_a").unwrap();
    let b = map.get("crate_b").unwrap();
    assert_eq!(a["details"]["classes"][0]["name"], "X1");
    assert_eq!(b["details"]["classes"][0]["name"], "X2");
}

#[test]
fn mermaid_without_a_has_no_edge_labels() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("a/src")).unwrap();
    std::fs::create_dir_all(dir.path().join("b/src")).unwrap();
    std::fs::write(
        dir.path().join("a/Cargo.toml"),
        "[package]\nname = \"a\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("b/Cargo.toml"),
        "[package]\nname = \"b\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("a/src/lib.rs"), "pub struct A(pub b::B);\n").unwrap();
    std::fs::write(dir.path().join("b/src/lib.rs"), "pub struct B;\n").unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"a\", \"b\"]\n",
    )
    .unwrap();

    add_dependency(dir.path(), "a", "b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-o", "mermaid"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(s.contains("a["));
    assert!(s.contains("b["));
    assert!(!s.contains("--|"));
    assert!(!s.contains("-->"));
}

#[test]
fn external_crate_excluded_without_x() {
    let ext = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(ext.path().join("src")).unwrap();
    std::fs::write(
        ext.path().join("Cargo.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(ext.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();

    let ws = create_workspace(&[("app", "use dep::Dep; pub struct App { d: Dep }")]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"{}\" }}\n",
            toml_path(ext.path())
        ),
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.current_dir(ws.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    assert!(v["meta"]["cargo-anatomy"]["target"].is_string());
    let arr = v.get("crates").unwrap().as_array().unwrap();
    assert_eq!(arr.len(), 1);
    assert_eq!(arr[0]["crate_name"].as_str().unwrap(), "app");
}

#[test]
fn external_scope_filters_to_named_package_only() {
    let leaf = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(leaf.path().join("src")).unwrap();
    std::fs::write(
        leaf.path().join("Cargo.toml"),
        "[package]\nname = \"myorg-leaf\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(leaf.path().join("src/lib.rs"), "pub struct Leaf;\n").unwrap();

    let core = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(core.path().join("src")).unwrap();
    std::fs::write(
        core.path().join("Cargo.toml"),
        format!(
            "[package]\nname = \"myorg-core\"\nversion = \"0.1.0\"\n[dependencies]\nmyorg-leaf = {{ path = \"{}\" }}\n",
            toml_path(leaf.path())
        ),
    )
    .unwrap();
    std::fs::write(
        core.path().join("src/lib.rs"),
        "pub struct Core(pub myorg_leaf::Leaf);\n",
    )
    .unwrap();

    let other = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(other.path().join("src")).unwrap();
    std::fs::write(
        other.path().join("Cargo.toml"),
        "[package]\nname = \"third-party\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(other.path().join("src/lib.rs"), "pub struct Other;\n").unwrap();

    let ws = create_workspace(&[(
        "app",
        "pub struct App(pub myorg_core::Core, pub third_party::Other);\n",
    )]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nmyorg-core = {{ path = \"{}\" }}\nthird-party = {{ path = \"{}\" }}\n",
            toml_path(core.path()),
            toml_path(other.path())
        ),
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-x", "--external-scope", "pkg:myorg-core"])
        .current_dir(ws.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let names: std::collections::HashSet<String> = v["crates"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["crate_name"].as_str().unwrap().to_string())
        .collect();
    assert!(names.contains("app"));
    assert!(names.contains("myorg-core"));
    assert!(!names.contains("myorg-leaf"));
    assert!(!names.contains("third-party"));
}

#[test]
fn external_scope_pkg_prefix_filters_namespace_crates() {
    let leaf = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(leaf.path().join("src")).unwrap();
    std::fs::write(
        leaf.path().join("Cargo.toml"),
        "[package]\nname = \"myorg-leaf\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(leaf.path().join("src/lib.rs"), "pub struct Leaf;\n").unwrap();

    let core = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(core.path().join("src")).unwrap();
    std::fs::write(
        core.path().join("Cargo.toml"),
        format!(
            "[package]\nname = \"myorg-core\"\nversion = \"0.1.0\"\n[dependencies]\nmyorg-leaf = {{ path = \"{}\" }}\n",
            toml_path(leaf.path())
        ),
    )
    .unwrap();
    std::fs::write(
        core.path().join("src/lib.rs"),
        "pub struct Core(pub myorg_leaf::Leaf);\n",
    )
    .unwrap();

    let other = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(other.path().join("src")).unwrap();
    std::fs::write(
        other.path().join("Cargo.toml"),
        "[package]\nname = \"third-party\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(other.path().join("src/lib.rs"), "pub struct Other;\n").unwrap();

    let ws = create_workspace(&[(
        "app",
        "pub struct App(pub myorg_core::Core, pub third_party::Other);\n",
    )]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nmyorg-core = {{ path = \"{}\" }}\nthird-party = {{ path = \"{}\" }}\n",
            toml_path(core.path()),
            toml_path(other.path())
        ),
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-x", "--external-scope", "pkg-prefix:myorg-"])
        .current_dir(ws.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let names: std::collections::HashSet<String> = v["crates"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["crate_name"].as_str().unwrap().to_string())
        .collect();
    assert!(names.contains("app"));
    assert!(names.contains("myorg-core"));
    assert!(!names.contains("myorg-leaf"));
    assert!(!names.contains("third-party"));
}

#[test]
fn external_scope_dep_matches_dependency_alias() {
    let dep = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dep.path().join("src")).unwrap();
    std::fs::write(
        dep.path().join("Cargo.toml"),
        "[package]\nname = \"actual-dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(dep.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();

    let ws = create_workspace(&[("app", "pub struct App(pub dep_alias::Dep);\n")]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep_alias = {{ package = \"actual-dep\", path = \"{}\" }}\n",
            toml_path(dep.path())
        ),
    )
    .unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-x", "--external-scope", "dep:dep_alias"])
        .current_dir(ws.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let names: std::collections::HashSet<String> = v["crates"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["crate_name"].as_str().unwrap().to_string())
        .collect();
    assert!(names.contains("app"));
    assert!(names.contains("actual-dep"));
    let app = find_package(&v, "app");
    assert_eq!(app["metrics"]["ce"], 1);
    assert_eq!(
        app["details"]["external_depends_on"]["App"]["actual_dep"],
        serde_json::json!(["Dep"])
    );
    assert_eq!(find_package(&v, "actual-dep")["metrics"]["ca"], 1);
}

#[test]
fn include_external_and_scopes_select_only_direct_dependencies() {
    let c = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(c.path().join("src")).unwrap();
    std::fs::write(
        c.path().join("Cargo.toml"),
        "[package]\nname = \"external-c\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let transitive_source = c.path().join("src/lib.rs");
    std::fs::write(&transitive_source, "pub struct").unwrap();

    let b = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(b.path().join("src")).unwrap();
    std::fs::write(
        b.path().join("Cargo.toml"),
        format!(
            "[package]\nname = \"external-b\"\nversion = \"0.1.0\"\n[dependencies]\nexternal-c = {{ path = \"{}\" }}\n",
            toml_path(c.path())
        ),
    )
    .unwrap();
    std::fs::write(
        b.path().join("src/lib.rs"),
        "pub struct B(pub external_c::C);\n",
    )
    .unwrap();

    let other = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(other.path().join("src")).unwrap();
    std::fs::write(
        other.path().join("Cargo.toml"),
        "[package]\nname = \"other-dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(other.path().join("src/lib.rs"), "pub struct Other;\n").unwrap();

    let ws = create_workspace(&[(
        "app",
        "pub struct App(pub external_b::B, pub other_dep::Other);\n",
    )]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nexternal-b = {{ path = \"{}\" }}\nother-dep = {{ path = \"{}\" }}\n",
            toml_path(b.path()),
            toml_path(other.path())
        ),
    )
    .unwrap();

    let report = json_report(ws.path(), &["-x"]);
    assert_eq!(package_names(&report), ["app", "external-b", "other-dep"]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["ce"], 1);
    assert_eq!(find_package(&report, "external-b")["metrics"]["ce"], 0);

    let args = ["-x", "--external-scope", "pkg:external-b,pkg:external-c"];
    let report = json_report(ws.path(), &args);
    assert_eq!(package_names(&report), ["app", "external-b"]);

    // A dependency of a second member is still direct, even if it is also reached transitively.
    std::fs::write(transitive_source, "pub struct C;\n").unwrap();
    std::fs::create_dir_all(ws.path().join("tool/src")).unwrap();
    std::fs::write(
        ws.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"app\", \"tool\"]\n",
    )
    .unwrap();
    std::fs::write(
        ws.path().join("tool/Cargo.toml"),
        format!(
            "[package]\nname = \"tool\"\nversion = \"0.1.0\"\nedition = \"2021\"\n[dependencies]\nexternal-c = {{ path = \"{}\" }}\n",
            toml_path(c.path())
        ),
    ).unwrap();
    std::fs::write(
        ws.path().join("tool/src/lib.rs"),
        "pub struct Tool(pub external_c::C);",
    )
    .unwrap();
    let report = json_report(ws.path(), &args);
    assert_eq!(
        package_names(&report),
        ["app", "external-b", "external-c", "tool"]
    );
    assert_eq!(find_package(&report, "external-c")["metrics"]["ca"], 2);
}

#[test]
fn external_scope_dep_ignores_non_workspace_dependency_edges() {
    let leaf = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(leaf.path().join("src")).unwrap();
    std::fs::write(
        leaf.path().join("Cargo.toml"),
        "[package]\nname = \"external-leaf\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(leaf.path().join("src/lib.rs"), "pub struct Leaf;\n").unwrap();

    let core = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(core.path().join("src")).unwrap();
    std::fs::write(
        core.path().join("Cargo.toml"),
        format!(
            "[package]\nname = \"external-core\"\nversion = \"0.1.0\"\n[dependencies]\nleaf_alias = {{ package = \"external-leaf\", path = \"{}\" }}\n",
            toml_path(leaf.path())
        ),
    )
    .unwrap();
    std::fs::write(
        core.path().join("src/lib.rs"),
        "pub struct Core(pub leaf_alias::Leaf);\n",
    )
    .unwrap();

    let ws = create_workspace(&[("app", "pub struct App;\n")]);
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nexternal-core = {{ path = \"{}\" }}\n",
            toml_path(core.path())
        ),
    )
    .unwrap();

    for selector in ["dep:leaf_alias", "pkg:external-leaf", "crate:external_leaf"] {
        let failure = cargo_bin_cmd!("cargo-anatomy")
            .args(["-x", "--external-scope", selector])
            .current_dir(ws.path())
            .assert()
            .failure();
        assert_contains(
            &failure.get_output().stderr,
            "no external crates matched --external-scope",
        );
    }
}

#[test]
fn external_scope_requires_x() {
    let dir = create_workspace(&[("app", "pub struct App;\n")]);
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["--external-scope", "pkg:foo"])
        .current_dir(dir.path());
    let assert = cmd.assert().failure();
    let err = String::from_utf8_lossy(&assert.get_output().stderr);
    assert!(err.contains("--external-scope requires -x/--include-external"));
}

#[test]
fn no_crate_root_in_outputs() {
    let dir = create_workspace(&[
        ("a", "use b::Foo; pub struct A;\n"),
        ("b", "pub struct Foo;\n"),
    ]);

    add_dependency(dir.path(), "a", "b");
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "json", "--show-types-crates", "a,b", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(!s.contains("__crate_root"));

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "mermaid", "--show-types-crates", "a,b", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(!s.contains("__crate_root"));

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-a", "-o", "dot", "--show-types-crates", "a,b", "-x"])
        .current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let s = String::from_utf8_lossy(&out);
    assert!(!s.contains("__crate_root"));
}

#[test]
fn custom_config_thresholds() {
    let dir = create_workspace(&[("pkg", "pub trait T {} pub struct S;\n")]);
    let config = r#"
[evaluation]
  [evaluation.abstraction]
  abstract_min = 0.4
  concrete_max = 0.3
"#;
    std::fs::write(dir.path().join("anatomy.toml"), config).unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["-c", "anatomy.toml"]).current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    assert!(v["meta"]["cargo-anatomy"]["target"].is_string());
    let arr = v.get("crates").unwrap().as_array().unwrap();
    assert_eq!(arr[0]["evaluation"]["a"], "abstract");
}

#[test]
fn dotfile_used_as_default_config() {
    let dir = create_workspace(&[("pkg", "pub trait T {} pub struct S;\n")]);
    let config = r#"
[evaluation]
  [evaluation.abstraction]
  abstract_min = 0.4
  concrete_max = 0.3
"#;
    std::fs::write(dir.path().join(".anatomy.toml"), config).unwrap();

    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.current_dir(dir.path());
    let out = cmd.assert().get_output().stdout.clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    assert_eq!(v["crates"][0]["evaluation"]["a"], "abstract");
}

#[test]
fn init_creates_config() {
    let dir = tempfile::tempdir().unwrap();
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.arg("init").current_dir(dir.path());
    cmd.assert().success();
    let path = dir.path().join(".anatomy.toml");
    assert!(path.exists());
    let contents = std::fs::read_to_string(path).unwrap();
    assert!(contents.contains("[evaluation]"));
    assert!(contents.contains("abstract_min"));
}

#[test]
fn fails_on_h_lt() {
    let dir = create_workspace(&[("pkg", "pub struct S;\n")]);
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["--h-lt", "1.1"]).current_dir(dir.path());
    cmd.assert().failure();
}

#[test]
fn fails_on_d_prime_ge() {
    let dir = create_workspace(&[("pkg", "pub struct S;\n")]);
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(["--d-prime-ge", "0.9"]).current_dir(dir.path());
    cmd.assert().failure();
}

fn package_names(report: &serde_json::Value) -> Vec<&str> {
    let mut names: Vec<_> = report["crates"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["crate_name"].as_str().unwrap())
        .collect();
    names.sort_unstable();
    names
}

fn find_package<'a>(report: &'a serde_json::Value, name: &str) -> &'a serde_json::Value {
    report["crates"]
        .as_array()
        .unwrap()
        .iter()
        .find(|pkg| pkg["crate_name"] == name)
        .unwrap_or_else(|| panic!("package {name} missing from {report}"))
}

fn assert_contains(bytes: &[u8], expected: &str) {
    let text = String::from_utf8_lossy(bytes);
    assert!(text.contains(expected), "missing {expected:?} in {text}");
}

fn json_report(root: &Path, args: &[&str]) -> serde_json::Value {
    let output = cargo_bin_cmd!("cargo-anatomy")
        .arg("-a")
        .args(args)
        .current_dir(root)
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    serde_json::from_slice(&output).unwrap()
}

#[test]
fn keeps_module_definitions_and_imports_separate() {
    let dir = create_workspace(&[
        ("dep", "pub struct Thing;"),
        (
            "app",
            r#"
            pub mod left {
                pub struct UsesImported(pub Imported);
                use dep::Thing as Imported;
                pub trait Item {}
            }
            pub mod right {
                pub trait Item {}
                pub struct Imported;
                pub struct UsesLocal(pub Imported);
                pub mod child {
                    pub struct UsesParent(pub super::Imported);
                }
            }
        "#,
        ),
    ]);
    add_dependency(dir.path(), "app", "dep");

    let report = json_report(dir.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["n"], 6);
    assert_eq!(app["metrics"]["a"], 2.0 / 6.0);
    assert_eq!(app["metrics"]["r"], 2);
    assert_eq!(app["metrics"]["ce"], 1);
    let details = &app["details"];
    let names: Vec<_> = details["classes"]
        .as_array()
        .unwrap()
        .iter()
        .map(|item| item["name"].as_str().unwrap())
        .collect();
    assert!(names.contains(&"left::Item"));
    assert!(names.contains(&"right::Item"));
    assert_eq!(
        details["external_depends_on"]["UsesImported"]["dep"],
        serde_json::json!(["Thing"])
    );
    assert_eq!(
        details["internal_depends_on"]["UsesLocal"],
        serde_json::json!(["Imported"])
    );
    assert_eq!(
        details["internal_depends_on"]["UsesParent"],
        serde_json::json!(["Imported"])
    );
    assert_eq!(find_package(&report, "dep")["metrics"]["ca"], 1);

    let diagram = cargo_bin_cmd!("cargo-anatomy")
        .args(["-a", "-o", "mermaid", "--show-types-crates", "app"])
        .current_dir(dir.path())
        .assert()
        .success();
    assert_contains(
        &diagram.get_output().stdout,
        "app_left__Item[\"left::Item\"]",
    );
    assert_contains(
        &diagram.get_output().stdout,
        "app_right__Item[\"right::Item\"]",
    );
}

#[test]
fn expanded_diagrams_group_symbols_by_defining_module() {
    let dir = create_workspace(&[
        (
            "app",
            r#"
                pub struct Root(pub domain::Model);
                pub fn module_domain() {}
                pub mod domain;
                pub mod other { pub trait Item {} }
                pub mod empty {}
            "#,
        ),
        ("dep", "pub struct External;"),
    ]);
    add_dependency(dir.path(), "app", "dep");
    std::fs::write(
        dir.path().join("app/src/domain.rs"),
        r#"
            pub struct Model(pub model::Record);
            pub trait Item {}
            pub const LIMIT: usize = 1;
            pub fn get_limit() -> usize { LIMIT }
            pub mod model { pub struct Record(pub dep::External); }
        "#,
    )
    .unwrap();

    let mermaid = diagram(
        dir.path(),
        &["-a", "-o", "mermaid", "--show-types-crates-all"],
    );
    for line in [
        r#"        app_Root["Root"]"#,
        r#"        app_module_domain["module_domain"]"#,
        r#"        subgraph app_module_domain_2["domain"]"#,
        r#"            app_Model["Model"]"#,
        r#"            app_LIMIT["LIMIT"]"#,
        r#"            app_domain__Item["domain::Item"]"#,
        r#"            subgraph app_module_domain_2_module_model["model"]"#,
        r#"                app_Record["Record"]"#,
        r#"        subgraph app_module_other["other"]"#,
        r#"            app_other__Item["other::Item"]"#,
        "    app_Root --> app_Model",
        "    app_Model --> app_Record",
        "    app_get_limit --> app_LIMIT",
        "    app_Record --> dep_External",
    ] {
        assert!(mermaid.lines().any(|actual| actual == line), "{mermaid}");
    }
    assert!(!mermaid.contains("app_module_empty"), "{mermaid}");

    let dot = diagram(
        dir.path(),
        &["--graph=symbols", "-o", "dot", "--show-types-crates", "app"],
    );
    for line in [
        r#"        "app_Root" [label="Root"];"#,
        "        subgraph cluster_app_module_domain_2 {",
        r#"            label="domain";"#,
        r#"            "app_Model" [label="Model"];"#,
        "            subgraph cluster_app_module_domain_2_module_model {",
        r#"                label="model";"#,
        r#"                "app_Record" [label="Record"];"#,
        r#"    "app_Model" -> "app_Record";"#,
        r#"    "app_Record" -> "dep";"#,
    ] {
        assert!(dot.lines().any(|actual| actual == line), "{dot}");
    }
}

#[test]
fn resolves_same_library_name_using_each_packages_dependency_aliases() {
    let dir = create_workspace(&[
        ("first", "pub struct Mark;"),
        ("second", "pub struct Mark;"),
        ("first_user", "pub struct App(pub source::Mark);"),
        ("second_user", "pub struct App(pub source::Mark);"),
        ("unrelated", "pub struct Other;"),
    ]);
    for name in ["first", "second"] {
        let mut manifest = std::fs::OpenOptions::new()
            .append(true)
            .open(dir.path().join(name).join("Cargo.toml"))
            .unwrap();
        write!(manifest, "\n[lib]\nname = \"shared\"\n").unwrap();
        let mut manifest = std::fs::OpenOptions::new()
            .append(true)
            .open(dir.path().join(format!("{name}_user/Cargo.toml")))
            .unwrap();
        write!(
            manifest,
            "\n[dependencies]\nsource = {{ package = \"{name}\", path = \"../{name}\" }}\n"
        )
        .unwrap();
    }

    for args in [&[][..], &["-x"][..]] {
        let report = json_report(dir.path(), args);
        assert_eq!(report["crates"].as_array().unwrap().len(), 5);
        for name in ["first", "second"] {
            let consumer = find_package(&report, &format!("{name}_user"));
            assert_eq!(consumer["metrics"]["ce"], 1);
            let dependencies = consumer["details"]["external_depends_on"]["App"]
                .as_object()
                .unwrap();
            assert_eq!(dependencies.len(), 1);
            assert_eq!(
                dependencies[&format!("shared@{name}")],
                serde_json::json!(["Mark"])
            );
            assert_eq!(find_package(&report, name)["metrics"]["ca"], 1);
        }
        assert_eq!(find_package(&report, "unrelated")["metrics"]["ce"], 0);
    }
}

#[test]
fn resolves_two_versions_of_one_external_package() {
    let dir = create_workspace(&[("app", "pub struct App(pub old::Old, pub new::New);")]);
    let old = create_workspace(&[("versioned", "pub struct Old;")]);
    let new = create_workspace(&[("versioned", "pub struct New;")]);
    std::fs::write(
        new.path().join("versioned/Cargo.toml"),
        "[package]\nname = \"versioned\"\nversion = \"0.2.0\"\n",
    )
    .unwrap();
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(dir.path().join("app/Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        "\n[dependencies]\nold = {{ package = \"versioned\", path = \"{}\" }}\nnew = {{ package = \"versioned\", path = \"{}\" }}\n",
        toml_path(&old.path().join("versioned")),
        toml_path(&new.path().join("versioned")),
    ).unwrap();

    let report = json_report(dir.path(), &["-x"]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["ce"], 1);
    for (version, symbol) in [("0.1.0", "Old"), ("0.2.0", "New")] {
        let name = format!("versioned@{version}");
        assert_eq!(find_package(&report, &name)["metrics"]["ca"], 1);
        assert_eq!(
            app["details"]["external_depends_on"]["App"][format!("versioned@{name}")],
            serde_json::json!([symbol])
        );
    }
}

#[test]
fn follows_cargo_targets_and_active_module_declarations() {
    let dir = create_workspace(&[(
        "app",
        r#"
            pub mod models;
            #[cfg(any(test, feature = "disabled"))] mod missing;
            #[cfg(not(test))] pub mod tests;
            #[cfg_attr(feature = "special", path = "extra/explicit.rs")] pub mod custom;
            #[cfg_attr(feature = "special", cfg(not(feature = "special")))] mod also_missing;
            #[test] fn unit_test() { struct TestOnly; }
            pub struct App {
                #[cfg(test)]
                fake: models::Unused,
                #[cfg(not(test))]
                real: models::Record,
            }
        "#,
    )]);
    let app = dir.path().join("app");
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(app.join("Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        "\n[features]\ndefault = [\"special\"]\nspecial = []\ndisabled = []\n\
         \n[[bin]]\nname = \"disabled-bin\"\npath = \"skipped.rs\"\nrequired-features = [\"disabled\"]\n"
    ).unwrap();
    for (name, source) in [
        (
            "src/models.rs",
            "pub struct Record; pub struct Unused; pub mod child;",
        ),
        (
            "src/models/child.rs",
            "pub struct Child(pub super::Record);",
        ),
        ("src/tests/mod.rs", "pub struct Production;"),
        (
            "src/extra/explicit.rs",
            "pub struct Explicit; pub mod leaf;",
        ),
        ("src/extra/leaf.rs", "pub struct Leaf;"),
        ("src/bin/helper.rs", "pub trait Counted {} fn main() {}"),
        ("src/unused.rs", "here is an invalid Rust file"),
        ("skipped.rs", "here is another invalid Rust file"),
    ] {
        let path = app.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, source).unwrap();
    }

    let report = json_report(dir.path(), &[]);
    let result = find_package(&report, "app");
    assert_eq!(result["metrics"]["n"], 9);
    assert_eq!(result["metrics"]["a"], 1.0 / 9.0);
    assert_eq!(result["metrics"]["r"], 2);
    assert_eq!(
        result["details"]["internal_depends_on"],
        serde_json::json!({"App": ["Record"], "Child": ["Record"]})
    );
    let names: Vec<_> = result["details"]["classes"]
        .as_array()
        .unwrap()
        .iter()
        .map(|class| class["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        [
            "App",
            "Child",
            "Counted",
            "Explicit",
            "Leaf",
            "Production",
            "Record",
            "Unused",
            "main"
        ]
    );
}

#[test]
fn reads_a_proc_macro_library_from_its_cargo_target_path() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[package]\nname = \"project\"\nversion = \"0.1.0\"\n[lib]\nname = \"custom_lib\"\nproc-macro = true\npath = \"macros.rs\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("macros.rs"),
        "extern crate proc_macro;\nstruct Private;\n#[proc_macro] pub fn identity(input: proc_macro::TokenStream) -> proc_macro::TokenStream { input }",
    )
    .unwrap();
    let report = json_report(dir.path(), &[]);
    assert_eq!(
        find_package(&report, "project")["details"]["classes"][0]["name"],
        "Private"
    );
}

#[test]
fn cohesion_and_coupling_count_free_functions_as_class_like_definitions() {
    let dir = create_workspace(&[
        (
            "app",
            r#"
            pub struct First(pub alpha::A, pub alpha::B, pub beta::C);
            pub struct Second(pub alpha::A);
            pub struct FunctionCaller;
            impl FunctionCaller {
                pub fn call() { alpha::helper(); let _ = free(beta::C); }
            }
            pub trait Port { fn run(&self) -> beta::C; }
            pub fn free(_: beta::C) -> alpha::A { alpha::A }
            fn unused() {}
            pub const VALUE: alpha::B = alpha::B;
        "#,
        ),
        ("alpha", "pub struct A; pub struct B; pub fn helper() {}"),
        ("beta", "pub struct C;"),
        ("caller", "pub struct Top(pub app::First);"),
    ]);
    for (source, destination) in [("app", "alpha"), ("app", "beta"), ("caller", "app")] {
        let mut manifest = std::fs::OpenOptions::new()
            .append(true)
            .open(dir.path().join(source).join("Cargo.toml"))
            .unwrap();
        if destination != "beta" {
            writeln!(manifest, "\n[dependencies]").unwrap();
        }
        writeln!(
            manifest,
            "{destination} = {{ path = \"../{destination}\" }}"
        )
        .unwrap();
    }
    let report = json_report(dir.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["n"], 6);
    assert_eq!(app["metrics"]["r"], 1);
    assert_eq!(app["metrics"]["h"], 2.0 / 6.0);
    assert_eq!(app["metrics"]["a"], 1.0 / 6.0);
    assert_eq!(app["metrics"]["ce"], 5);
    assert_eq!(app["metrics"]["ca"], 1);
    assert_eq!(app["metrics"]["i"], 5.0 / 6.0);
    assert_eq!(find_package(&report, "alpha")["metrics"]["ca"], 4);
    assert_eq!(find_package(&report, "beta")["metrics"]["ca"], 4);
    assert_eq!(
        app["details"]["internal_depends_on"]["FunctionCaller"],
        serde_json::json!(["free"])
    );
    for name in ["free", "unused"] {
        assert!(app["details"]["classes"]
            .as_array()
            .unwrap()
            .contains(&serde_json::json!({"name": name, "kind": "Function"})));
    }
    assert_eq!(
        app["details"]["external_depends_on"]["FunctionCaller"]["alpha"],
        serde_json::json!(["helper"])
    );
    assert_eq!(
        app["details"]["external_depends_on"]["free"]["alpha"],
        serde_json::json!(["A"])
    );
    assert_eq!(
        app["details"]["external_depends_on"]["VALUE"]["alpha"],
        serde_json::json!(["B"])
    );

    let diagram = cargo_bin_cmd!("cargo-anatomy")
        .args(["-a", "-o", "dot"])
        .current_dir(dir.path())
        .assert()
        .success();
    assert_contains(
        &diagram.get_output().stdout,
        "\"app\" -> \"alpha\" [taillabel=\"4\"]",
    );
    assert_contains(
        &diagram.get_output().stdout,
        "\"app\" -> \"beta\" [taillabel=\"4\"]",
    );
}

#[test]
fn pattern_bindings_do_not_count_as_function_dependencies() {
    let ws = create_workspace(&[
        (
            "upstream",
            "pub struct Reply; pub fn helper() -> Reply { Reply }",
        ),
        (
            "app",
            r#"
            use upstream::helper;

            fn local() -> u32 { 1 }
            fn value() -> u32 { 2 }
            struct Fields { helper: u32, _other: u32 }

            pub fn closure() {
                let _ = |(local, helper): (u32, u32)| local + helper;
            }
            pub fn match_arm() {
                match Some(Some(1u32)) {
                    Some(local @ Some(_)) if let Some(helper) = local && helper > 0 => {
                        let _ = (local, helper);
                    }
                    _ => {}
                }
            }
            pub fn if_let() {
                if let Some(value) = Some(value()) && value > 0
                    && let Some(helper) = Some(value) && helper > 0
                {
                    let _ = (value, helper);
                } else {
                    let _ = value();
                }
            }
            pub fn for_loop() {
                for (local, helper) in [(local(), 1u32)] {
                    let _ = local + helper;
                }
            }
            pub fn while_let(mut item: Option<u32>) {
                while let Some(helper) = item.take() && helper > 0 {
                    let _ = helper;
                }
            }
            pub fn destructured((local, helper): (u32, u32)) {
                let [value] = [local + helper];
                let _ = value;
            }
            pub fn let_else(input: Option<(u32, u32)>) {
                let Some((value, helper)) = input else {
                    let _ = value();
                    return;
                };
                let _ = (value, helper);
            }
            pub fn struct_shorthand() {
                let Fields { helper, .. } = Fields { helper: 1, _other: 2 };
                let _ = helper;
            }
            pub fn for_reference() {
                for &(local, helper) in &[(1u32, 2u32)] {
                    let _ = local + helper;
                }
            }
            pub fn local_callback() {
                let helper = || 1u8;
                let _ = helper().wrapping_add(1);
            }
            pub fn qualified_call(helper: u32) {
                let _ = helper;
                let _ = upstream::helper();
            }
            "#,
        ),
    ]);
    add_dependency(ws.path(), "app", "upstream");
    let manifest = ws.path().join("app/Cargo.toml");
    let source = std::fs::read_to_string(&manifest).unwrap();
    std::fs::write(manifest, source.replace("\"2021\"", "\"2024\"")).unwrap();

    let report = json_report(ws.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["r"], 4, "{app}");
    assert_eq!(app["metrics"]["ce"], 1, "{app}");
    assert_eq!(find_package(&report, "upstream")["metrics"]["ca"], 1);
    assert_eq!(
        app["details"]["internal_depends_on"],
        serde_json::json!({
            "for_loop": ["local"],
            "if_let": ["value"],
            "let_else": ["value"],
            "struct_shorthand": ["Fields"]
        })
    );
    assert_eq!(
        app["details"]["external_depends_on"],
        serde_json::json!({"qualified_call": {"upstream": ["helper"]}})
    );
}

#[test]
fn resolves_pattern_paths_and_restricts_local_bindings_to_their_scope() {
    let ws = create_workspace(&[
        (
            "upstream",
            r#"
            pub const LIMIT: u8 = 1;
            pub struct Unit;
            pub enum Mode { Ready, Idle }
            pub fn make_unit() -> Unit { Unit }
            pub fn make_mode() -> Mode { Mode::Ready }
            "#,
        ),
        (
            "app",
            r#"
            use upstream::{LIMIT, Unit, Mode::Ready as Chosen};
            use upstream::Mode::*;
            use upstream::LIMIT as masked;

            pub fn patterns(x: u8) {
                let Unit = upstream::make_unit();
                match x { LIMIT => (), _ => () }
            }

            pub fn aliased_variant() {
                match upstream::make_mode() { Chosen => (), _ => () }
            }

            pub fn glob_variant() {
                match upstream::make_mode() { Idle | Ready => () }
            }

            pub fn binds_local() {
                fn masked() -> u8 { 3 }
                let masked = 42;
                let _ = masked;
            }

            pub fn local_and_nested() {
                let callback = 42;
                let _ = callback;
                fn nested() -> u8 {
                    fn callback() -> u8 { 3 }
                    callback()
                }
                let _ = nested();
            }
            "#,
        ),
    ]);
    add_dependency(ws.path(), "app", "upstream");
    let report = json_report(ws.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(
        app["details"]["external_depends_on"],
        serde_json::json!({
            "aliased_variant": {"upstream": ["Mode", "make_mode"]},
            "glob_variant": {"upstream": ["Mode", "make_mode"]},
            "patterns": {"upstream": ["LIMIT", "Unit", "make_unit"]}
        })
    );
    assert_eq!(
        app["details"]["internal_depends_on"],
        serde_json::json!({"local_and_nested": ["nested"], "nested": ["callback"]})
    );
}

#[test]
fn rejects_invalid_formats_and_thresholds() {
    let dir = create_workspace(&[("pkg", "pub struct Type;")]);
    for (flag, value, message) in [
        ("-o", "jsno", "unknown output format"),
        ("--h-lt", "oops", "finite number"),
        ("--h-le", "NaN", "finite number"),
        ("--d-prime-gt", "inf", "finite number"),
        ("--d-prime-ge", "1e9999", "finite number"),
    ] {
        let failure = cargo_bin_cmd!("cargo-anatomy")
            .args([flag, value])
            .current_dir(dir.path())
            .assert()
            .code(2)
            .stdout("");
        assert_contains(&failure.get_output().stderr, message);
    }
    cargo_bin_cmd!("cargo-anatomy")
        .args(["--h-lt", "-1"])
        .current_dir(dir.path())
        .assert()
        .success();
}

#[test]
fn rejects_missing_or_invalid_configuration() {
    let dir = create_workspace(&[("pkg", "pub struct Type;")]);
    let failure = cargo_bin_cmd!("cargo-anatomy")
        .args(["-c", "missing.toml"])
        .current_dir(dir.path())
        .assert()
        .failure()
        .stdout("");
    assert_contains(
        &failure.get_output().stderr,
        "failed to read config missing.toml",
    );

    for (source, message) in [
        ("[bad", "failed to parse config"),
        (
            "[evaluation.cohesion]\nhigh_gt = nan",
            "evaluation.cohesion.high_gt must be finite",
        ),
        ("[evaluation.cohesion]\nhigh_tg = 1.0", "unknown field"),
    ] {
        std::fs::write(dir.path().join(".anatomy.toml"), source).unwrap();
        let failure = cargo_bin_cmd!("cargo-anatomy")
            .current_dir(dir.path())
            .assert()
            .failure()
            .stdout("");
        assert_contains(&failure.get_output().stderr, message);
    }
}

#[test]
fn inherits_default_features_through_workspace_path_dependencies() {
    let dir = create_workspace(&[
        ("app", "pub struct App(pub optional_dep::Flag);"),
        (
            "lib",
            "pub struct Dep; #[cfg(feature = \"extra\")] mod included; pub use included::Flag;",
        ),
    ]);
    std::fs::write(
        dir.path().join("app/Cargo.toml"),
        r#"
        [package]
        name = "app"
        version = "0.1.0"
        edition = "2021"
        [features]
        default = ["activate", "optional_dep?/extra"]
        activate = ["dep:optional_dep"]
        [dependencies]
        optional_dep = { package = "lib", path = "../lib", optional = true }
        "#,
    )
    .unwrap();
    let lib = dir.path().join("lib");
    std::fs::write(
        lib.join("Cargo.toml"),
        "[package]\nname = \"lib\"\nversion = \"0.1.0\"\n[features]\nextra = []\n",
    )
    .unwrap();
    std::fs::write(lib.join("src/included.rs"), "pub struct Flag;").unwrap();
    for args in [&[][..], &["-x"][..]] {
        let report = json_report(dir.path(), args);
        let app = find_package(&report, "app");
        assert_eq!(
            app["details"]["external_depends_on"]["App"]["lib"],
            serde_json::json!(["Flag"])
        );
        assert_eq!(find_package(&report, "lib")["metrics"]["ca"], 1);
    }
}

#[test]
fn distinguishes_a_library_and_binary_with_same_named_types() {
    let dir = create_workspace(&[("app", "pub struct Shared;")]);
    std::fs::write(
        dir.path().join("app/src/main.rs"),
        "pub struct Shared; pub struct Binary(pub app::Shared, pub Shared); fn main() {}",
    )
    .unwrap();

    let report = json_report(dir.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(app["metrics"]["n"], 4);
    assert_eq!(app["metrics"]["r"], 2);
    assert_eq!(app["metrics"]["ce"], 0);
    let classes: Vec<_> = app["details"]["classes"]
        .as_array()
        .unwrap()
        .iter()
        .map(|class| class["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        classes,
        ["Binary", "bin:app::Shared", "lib:app::Shared", "main"]
    );
    assert_eq!(
        app["details"]["internal_depends_on"]["Binary"],
        serde_json::json!(["bin:app::Shared", "lib:app::Shared"])
    );

    let mermaid = diagram(
        dir.path(),
        &["-a", "-o", "mermaid", "--show-types-crates", "app"],
    );
    for target in ["bin", "lib"] {
        let group = format!("        subgraph app_module_{target}_app[\"{target}:app\"]\n");
        let (_, contents) = mermaid
            .split_once(&group)
            .unwrap_or_else(|| panic!("missing {group} in {mermaid}"));
        let (contents, _) = contents.split_once("        end\n").unwrap();
        assert!(
            contents.contains(&format!("            app_{target}_app__Shared")),
            "{mermaid}"
        );
    }
}

#[test]
fn reports_conflicting_missing_and_invalid_module_files() {
    for (files, message) in [
        (&[][..], "module leaf needs"),
        (
            &[("leaf.rs", ""), ("leaf/mod.rs", "")][..],
            "module leaf has both",
        ),
        (&[("leaf.rs", "struct")][..], "leaf.rs:"),
        (
            &[("leaf.rs", "#[path = \"leaf.rs\"] mod repeated;")][..],
            "recursive module inclusion",
        ),
    ] {
        let dir = create_workspace(&[("app", "mod leaf;")]);
        let source = dir.path().join("app/src");
        for (name, content) in files {
            let path = source.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, content).unwrap();
        }
        let failure = cargo_bin_cmd!("cargo-anatomy")
            .current_dir(dir.path())
            .assert()
            .failure();
        assert_contains(&failure.get_output().stderr, message);
    }
}

#[test]
fn uses_manifest_dependency_key_to_select_a_custom_named_library() {
    let external = create_workspace(&[("custom-name", "pub struct External;")]);
    let external_pkg = external.path().join("custom-name");
    std::fs::write(
        external_pkg.join("Cargo.toml"),
        "[package]\nname = \"custom-name\"\nversion = \"0.1.0\"\n[lib]\nname = \"custom_target\"\n",
    )
    .unwrap();
    let dir = create_workspace(&[("app", "pub struct App(pub custom_target::External);")]);
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(dir.path().join("app/Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        "\n[dependencies]\ncustom-name = {{ path = \"{}\" }}\n",
        toml_path(&external_pkg)
    )
    .unwrap();

    let report = json_report(dir.path(), &["-x", "--external-scope", "dep:custom-name"]);
    let app = find_package(&report, "app");
    assert_eq!(
        app["details"]["external_depends_on"]["App"]["custom_target"],
        serde_json::json!(["External"])
    );
    assert_eq!(find_package(&report, "custom-name")["metrics"]["ca"], 1);
}

#[test]
fn prunes_inactive_enum_variant_and_method_references() {
    let dir = create_workspace(&[(
        "app",
        r#"
        pub struct Ordinary;
        pub struct Hidden;
        pub enum Selected {
            #[cfg(test)] TestOnly(Hidden),
            #[cfg(not(test))] Shipped(Ordinary),
        }
        pub trait Factory {
            #[cfg(test)]
            fn test_only(&self) -> Hidden;
            #[cfg(not(test))]
            fn shipped(&self) -> Ordinary;
        }
        impl Factory for Selected {
            #[cfg(test)]
            fn test_only(&self) -> Hidden { Hidden }
            #[cfg(not(test))]
            fn shipped(&self) -> Ordinary { Ordinary }
        }
        #[cfg(custom_build_condition)]
        mod custom_build_only;
    "#,
    )]);
    let report = json_report(dir.path(), &[]);
    let app = find_package(&report, "app");
    assert_eq!(
        app["details"]["internal_depends_on"],
        serde_json::json!({
            "Factory": ["Ordinary"],
            "Selected": ["Factory", "Ordinary"]
        })
    );
}

#[test]
fn include_external_uses_resolved_normal_dependencies() {
    let deps = create_workspace(&[
        ("regular", "pub struct Regular;"),
        ("platform", "pub struct Platform;"),
        ("off_target", "pub struct OffTarget;"),
        ("development", "pub struct Development;"),
        ("build", "pub struct Build;"),
        ("inactive", "pub struct Inactive;"),
        ("unused", "pub struct Unused;"),
    ]);
    let path = |name: &str| toml_path(&deps.path().join(name));
    let ws = create_workspace(&[(
        "app",
        "pub struct App(pub regular::Regular, pub platform::Platform);",
    )]);
    std::fs::write(
        ws.path().join("Cargo.toml"),
        format!(
            "[workspace]\nmembers = [\"app\"]\nresolver = \"2\"\n[workspace.dependencies]\nregular = {{ path = \"{}\" }}\nunused = {{ path = \"{}\" }}\n",
            path("regular"),
            path("unused"),
        ),
    )
    .unwrap();
    std::fs::write(
        ws.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [dependencies]\nregular.workspace = true\ninactive = {{ path = \"{}\", optional = true }}\n\
             [target.'cfg(all())'.dependencies]\nplatform = {{ path = \"{}\" }}\n\
             [target.'cfg(any())'.dependencies]\noff_target = {{ path = \"{}\" }}\n\
             [dev-dependencies]\ndevelopment = {{ path = \"{}\" }}\n\
             [build-dependencies]\nbuild = {{ path = \"{}\" }}\n",
            path("inactive"),
            path("platform"),
            path("off_target"),
            path("development"),
            path("build"),
        ),
    )
    .unwrap();
    std::fs::write(ws.path().join("app/build.rs"), "fn main() {}").unwrap();

    let report = json_report(ws.path(), &["--include-external"]);
    assert_eq!(package_names(&report), ["app", "platform", "regular"]);

    let report = json_report(
        ws.path(),
        &[
            "-x",
            "--external-scope",
            "dep:regular,dep:development,pkg:build,pkg:off_target",
        ],
    );
    assert_eq!(package_names(&report), ["app", "regular"]);
    assert_eq!(find_package(&report, "regular")["metrics"]["ca"], 1);

    let result = cargo_bin_cmd!("cargo-anatomy")
        .args([
            "--graph=cargo",
            "-o",
            "dot",
            "-x",
            "--external-scope",
            "dep:regular",
        ])
        .current_dir(ws.path())
        .assert()
        .success();
    let dot = String::from_utf8_lossy(&result.get_output().stdout);
    assert!(dot.contains("\"app\" -> \"regular\";"), "{dot}");
    assert!(dot.contains("matching [\"dep:regular\"]"), "{dot}");
    assert!(!dot.contains("\"platform\""), "{dot}");
}

#[test]
fn analyzes_bare_callable_trait_objects_from_legacy_dependencies() {
    let external = tempfile::tempdir().unwrap();
    let source = external.path().join("src");
    std::fs::create_dir(&source).unwrap();
    std::fs::write(
        source.join("lib.rs"),
        "mod hooks;\npub use hooks::Callback;\npub struct Event;\n",
    )
    .unwrap();
    std::fs::write(
        source.join("hooks.rs"),
        r#"
        #![allow(bare_trait_objects)]
        use super::Event;
        use std::ops::FnMut as Call;

        pub type Callback = Fn(&Event) + Sync + Send + 'static;
        pub type Qualified = Box<for<'a> ::std::ops::Fn(&'a Event) -> Event>;
        pub type Nested = Box<Call(&Fn(Event))>;

        pub fn setup() {
            (|| {
                type Local = Fn(&Event) + Sync + Send + 'static;
                let _: Option<Box<Local>> = None;
            })();
        }
        "#,
    )
    .unwrap();

    let ws = create_workspace(&[("app", "pub struct App(pub Box<legacy::Callback>);")]);
    let mut manifest = std::fs::OpenOptions::new()
        .append(true)
        .open(ws.path().join("app/Cargo.toml"))
        .unwrap();
    write!(
        manifest,
        "\n[dependencies]\nlegacy = {{ path = \"{}\" }}\n",
        toml_path(external.path())
    )
    .unwrap();

    for edition in ["2015", "2018"] {
        std::fs::write(
            external.path().join("Cargo.toml"),
            format!("[package]\nname = \"legacy\"\nversion = \"0.1.0\"\nedition = \"{edition}\"\n"),
        )
        .unwrap();
        let report = json_report(ws.path(), &["-x"]);
        let package = find_package(&report, "legacy");
        assert_eq!(package["metrics"]["n"], 6);
        assert_eq!(package["metrics"]["r"], 5);
        assert_eq!(
            package["details"]["internal_depends_on"],
            serde_json::json!({
                "Callback": ["Event"],
                "Qualified": ["Event"],
                "Nested": ["Event"],
                "Local": ["Event"],
                "setup": ["Local"],
            }),
        );
        assert_eq!(package["metrics"]["ca"], 1);
    }
}

#[test]
fn reports_syntax_errors_at_the_original_location() {
    let source = "pub struct Event;\npub type Callback = Fn(&Event) + Send;\npub type Broken = ;\n";
    for (edition, expected) in [("2021", "lib.rs:2:"), ("2018", "lib.rs:3:")] {
        let ws = create_workspace(&[("app", source)]);
        std::fs::write(
            ws.path().join("app/Cargo.toml"),
            format!("[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"{edition}\"\n"),
        )
        .unwrap();
        let failure = cargo_bin_cmd!("cargo-anatomy")
            .current_dir(ws.path())
            .assert()
            .failure()
            .stdout("");
        assert_contains(&failure.get_output().stderr, expected);
    }
}

/// `app` uses `core` and `base`, `core` uses `base`, `other` uses `base`.
fn focus_workspace() -> tempfile::TempDir {
    let dir = create_workspace(&[
        (
            "app",
            "pub struct App;\npub fn run(_: core_lib::Core, _: base::Base) {}\n",
        ),
        (
            "core_lib",
            "pub struct Core;\npub struct Inner(pub Core);\npub fn make(_: base::Base) {}\n",
        ),
        ("base", "pub struct Base;\n"),
        ("other", "pub struct Other;\npub fn run(_: base::Base) {}\n"),
    ]);
    for (consumer, dependencies) in [
        ("app", &["core_lib", "base"][..]),
        ("core_lib", &["base"][..]),
        ("other", &["base"][..]),
    ] {
        let mut manifest = std::fs::OpenOptions::new()
            .append(true)
            .open(dir.path().join(consumer).join("Cargo.toml"))
            .unwrap();
        writeln!(manifest, "\n[dependencies]").unwrap();
        for dependency in dependencies {
            writeln!(manifest, "{dependency} = {{ path = \"../{dependency}\" }}").unwrap();
        }
    }
    dir
}

fn diagram(root: &Path, args: &[&str]) -> String {
    let mut cmd = cargo_bin_cmd!("cargo-anatomy");
    cmd.args(args).current_dir(root);
    String::from_utf8(cmd.assert().success().get_output().stdout.clone()).unwrap()
}

#[test]
fn focus_keeps_direct_neighbours_and_edges_that_touch_the_focus() {
    let dir = focus_workspace();
    let root = dir.path();

    let full = diagram(root, &["-a", "-o", "mermaid"]);
    let focused = diagram(root, &["-a", "-o", "mermaid", "--focus", "core_lib"]);
    assert!(focused.contains("%% focus=core_lib\n"), "{focused}");
    assert!(focused.contains("app --|1|--> core_lib"), "{focused}");
    assert!(focused.contains("core_lib --|1|--> base"), "{focused}");
    assert!(
        focused.contains("style core_lib stroke-width:4px"),
        "{focused}"
    );
    // Edges between two neighbours and packages away from the focus are left out.
    assert!(full.contains("app --|1|--> base"), "{full}");
    assert!(!focused.contains("app --|1|--> base"), "{focused}");
    assert!(full.contains("    other["), "{full}");
    assert!(!focused.contains("other"), "{focused}");
    // Metrics are those of the whole workspace, not of the drawn part.
    let label = |out: &str, name: &str| {
        let line = out
            .lines()
            .find(|line| line.contains(&format!("{name}<br/>")));
        line.unwrap_or_else(|| panic!("missing {name} in {out}"))
            .to_string()
    };
    for name in ["app", "core_lib", "base"] {
        assert_eq!(label(&full, name), label(&focused, name));
    }

    let dot = diagram(root, &["-a", "-o", "dot", "--focus", "core_lib"]);
    assert!(dot.contains("// focus=core_lib\n"), "{dot}");
    assert!(dot.contains("penwidth=3];"), "{dot}");
    assert!(dot.contains(r#""app" -> "core_lib""#), "{dot}");
    assert!(!dot.contains(r#""app" -> "base""#), "{dot}");
    assert!(!dot.contains("other"), "{dot}");
}

#[test]
fn focus_follows_the_selected_graph_view_and_accepts_several_crates() {
    let dir = focus_workspace();
    let root = dir.path();

    let cargo = diagram(root, &["--graph=cargo", "-o", "mermaid", "--focus=other"]);
    assert!(cargo.contains("other --> base"), "{cargo}");
    assert!(!cargo.contains("app"), "{cargo}");
    assert!(!cargo.contains("core_lib"), "{cargo}");

    let symbols = diagram(
        root,
        &["--graph=symbols", "-o", "mermaid", "--focus=app,other"],
    );
    for edge in [
        r#"app -->|"1"| core_lib"#,
        r#"app -->|"1"| base"#,
        r#"other -->|"1"| base"#,
    ] {
        assert!(symbols.contains(edge), "{symbols}");
    }
    assert!(!symbols.contains("core_lib -->"), "{symbols}");

    // A focused package without edges is still drawn.
    let alone = create_workspace(&[("solo", "pub struct A;\n"), ("rest", "pub struct B;\n")]);
    let out = diagram(alone.path(), &["-a", "-o", "mermaid", "--focus=solo"]);
    assert!(out.contains("    solo["), "{out}");
    assert!(!out.contains("rest"), "{out}");
}

#[test]
fn focus_keeps_the_inner_edges_of_expanded_packages() {
    let dir = focus_workspace();
    let root = dir.path();
    let args = [
        "-a",
        "--show-types-crates",
        "core_lib",
        "--focus",
        "core_lib",
    ];

    let mermaid = diagram(root, &[&args[..], &["-o", "mermaid"]].concat());
    assert!(
        mermaid.contains("core_lib_Inner --> core_lib_Core"),
        "{mermaid}"
    );
    assert!(mermaid.contains("app --> core_lib_Core"), "{mermaid}");
    assert!(mermaid.contains("core_lib_make --> base"), "{mermaid}");
    assert!(
        mermaid.contains("style core_lib stroke-width:4px"),
        "{mermaid}"
    );
    assert!(!mermaid.contains("app --> base"), "{mermaid}");

    let dot = diagram(root, &[&args[..], &["-o", "dot"]].concat());
    assert!(dot.contains("        penwidth=3;"), "{dot}");

    // An expanded neighbour keeps its own edges, a package away from the focus does not.
    let neighbour = diagram(
        root,
        &[
            "-a",
            "-o",
            "mermaid",
            "--show-types-crates",
            "core_lib,other",
            "--focus",
            "app",
        ],
    );
    assert!(
        neighbour.contains("core_lib_Inner --> core_lib_Core"),
        "{neighbour}"
    );
    assert!(!neighbour.contains("other"), "{neighbour}");
}

#[test]
fn rejects_focus_without_a_diagram_edges_or_known_crates() {
    let dir = focus_workspace();
    for (args, message) in [
        (
            &["--focus", "app"][..],
            "--focus requires -o dot or -o mermaid",
        ),
        (
            &["-o", "mermaid", "--focus", "app"][..],
            "requires -a/--all",
        ),
        (
            &["-a", "-o", "mermaid", "--focus", "app,nope,missing"][..],
            "not analyzed: missing, nope",
        ),
    ] {
        let result = cargo_bin_cmd!("cargo-anatomy")
            .args(args)
            .current_dir(dir.path())
            .assert()
            .failure();
        assert_contains(&result.get_output().stderr, message);
    }
}

fn scatter_workspace() -> tempfile::TempDir {
    // app (I=1, A=0) and lib (I=0, A=0.5) with one more concrete leaf beside app.
    let dir = create_workspace(&[
        (
            "app",
            "use lib::Shape; pub struct App; impl Shape for App {}\n",
        ),
        ("lib", "pub trait Shape {}\npub struct Circle;\n"),
        ("tool", "use lib::Circle; pub struct Tool { c: Circle }\n"),
    ]);
    add_dependency(dir.path(), "app", "lib");
    add_dependency(dir.path(), "tool", "lib");
    dir
}

#[test]
fn json_and_yaml_include_scatter_data() {
    let dir = scatter_workspace();
    let out = cargo_bin_cmd!("cargo-anatomy")
        .current_dir(dir.path())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let scatter = &v["scatter"];
    assert_eq!(scatter["x"], "i");
    assert_eq!(scatter["y"], "a");
    assert_eq!(
        scatter["points"],
        serde_json::json!([
            { "number": 1, "x": 0.0, "y": 0.5, "evaluation": "balanced", "crates": ["lib"] },
            { "number": 2, "x": 1.0, "y": 0.0, "evaluation": "good", "crates": ["app", "tool"] },
        ])
    );
    // Signed distances: lib -0.5, app 0, tool 0.
    assert_eq!(scatter["distance"]["n"], 3);
    let mean = scatter["distance"]["mean"].as_f64().unwrap();
    let sigma = scatter["distance"]["sigma"].as_f64().unwrap();
    assert!((mean + 0.5 / 3.0).abs() < 1e-9);
    assert!((sigma - (0.25f64 / 3.0 - 0.25 / 9.0).sqrt()).abs() < 1e-9);

    let yaml = cargo_bin_cmd!("cargo-anatomy")
        .args(["-o", "yaml"])
        .current_dir(dir.path())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    let yaml = String::from_utf8_lossy(&yaml);
    assert!(yaml.contains("scatter:\n  x: i\n  y: a\n  distance:\n    n: 3\n"));
}

#[test]
fn outputs_svg_scatter_of_the_same_data() {
    let dir = scatter_workspace();
    let out = cargo_bin_cmd!("cargo-anatomy")
        .args(["-o", "svg"])
        .current_dir(dir.path())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    let svg = String::from_utf8_lossy(&out);
    assert!(svg.starts_with("<svg xmlns=\"http://www.w3.org/2000/svg\""));
    assert!(svg.trim_end().ends_with("</svg>"));
    assert_eq!(svg.matches("<svg").count(), 1);
    assert_eq!(svg.matches("<g").count(), svg.matches("</g>").count());
    assert_eq!(svg.matches("<text").count(), svg.matches("</text>").count());
    assert!(svg.contains("<title>1: lib\nI=0.00 A=0.50 balanced</title>"));
    assert!(svg.contains("<title>2: app, tool\nI=1.00 A=0.00 good</title>"));
    assert!(svg.contains("Z=±1 (σ = 0.24)"));
    assert!(svg.contains("over 3 workspace packages"));
    assert!(svg.contains("mean -0.17; Z lines are placed"));
    for name in [">lib<", ">app<", ">tool<"] {
        assert!(svg.contains(name), "the key names {name}");
    }
}

#[test]
fn scatter_statistics_cover_workspace_members_only() {
    let dir = tempfile::tempdir().unwrap();
    let external = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(external.path().join("src")).unwrap();
    std::fs::write(
        external.path().join("Cargo.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(external.path().join("src/lib.rs"), "pub struct Dep;\n").unwrap();
    std::fs::create_dir_all(dir.path().join("app/src")).unwrap();
    std::fs::write(
        dir.path().join("app/Cargo.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\ndep = {{ path = \"{}\" }}\n",
            toml_path(external.path())
        ),
    )
    .unwrap();
    std::fs::write(
        dir.path().join("app/src/lib.rs"),
        "use dep::Dep; pub struct App { d: Dep }\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"app\"]\n",
    )
    .unwrap();

    let out = cargo_bin_cmd!("cargo-anatomy")
        .arg("-x")
        .current_dir(dir.path())
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    let v: serde_json::Value = serde_json::from_slice(&out).unwrap();
    let scatter = &v["scatter"];
    // dep (I=0, A=0) is drawn, but only app (I=1, A=0) is measured.
    assert_eq!(scatter["points"].as_array().unwrap().len(), 2);
    assert_eq!(scatter["points"][0]["crates"], serde_json::json!(["dep"]));
    assert_eq!(scatter["distance"]["n"], 1);
    assert_eq!(scatter["distance"]["sigma"], 0.0);
}

#[test]
fn svg_rejects_diagram_only_options() {
    let dir = scatter_workspace();
    for (args, message) in [
        (
            vec!["-o", "svg", "--graph", "cargo"],
            "--graph cargo and --graph symbols require -o dot or -o mermaid",
        ),
        (
            vec!["-o", "svg", "--focus", "app"],
            "--focus requires -o dot or -o mermaid",
        ),
    ] {
        let out = cargo_bin_cmd!("cargo-anatomy")
            .args(&args)
            .current_dir(dir.path())
            .assert()
            .failure()
            .get_output()
            .stderr
            .clone();
        assert!(String::from_utf8_lossy(&out).contains(message), "{args:?}");
    }
}

#[test]
fn abstraction_measure_switches_everything_that_follows_from_it() {
    // lib offers one trait among three definitions (A = 0.33), but its only
    // dependent holds on to the trait (A_effective = 1). With I = 0 that puts lib
    // far from the main sequence by A and on it by A_effective.
    let dir = create_workspace(&[
        (
            "app",
            "use lib::Shape; pub struct App; impl Shape for App {}\n",
        ),
        (
            "lib",
            "pub trait Shape {}\npub struct Circle;\npub struct Square;\n",
        ),
    ]);
    add_dependency(dir.path(), "app", "lib");
    let stdout = |args: &[&str]| -> String {
        let out = cargo_bin_cmd!("cargo-anatomy")
            .args(args)
            .current_dir(dir.path())
            .assert()
            .success()
            .get_output()
            .stdout
            .clone();
        String::from_utf8(out).unwrap()
    };
    let report =
        |args: &[&str]| -> serde_json::Value { serde_json::from_str(&stdout(args)).unwrap() };

    // By default, and when asked for, everything is worked out from A.
    let offered = report(&["--abstraction", "a"]);
    assert_eq!(offered, report(&[]));
    assert_eq!(
        offered["meta"]["config"]["evaluation"]["abstraction"]["measure"],
        "a"
    );
    let lib = find_package(&offered, "lib");
    assert!((lib["metrics"]["a"].as_f64().unwrap() - 1.0 / 3.0).abs() < 1e-9);
    assert_eq!(lib["metrics"]["a_effective"], 1.0);
    assert!((lib["metrics"]["d_prime"].as_f64().unwrap() - 2.0 / 3.0).abs() < 1e-9);
    assert_eq!(lib["evaluation"]["a"], "mixed");
    assert_eq!(lib["evaluation"]["d_prime"], "painful");
    assert_eq!(offered["scatter"]["y"], "a");
    assert_eq!(
        offered["scatter"]["points"][0],
        serde_json::json!({ "number": 1, "x": 0.0, "y": 0.33, "evaluation": "painful", "crates": ["lib"] })
    );

    // With a_effective the two measures themselves stay, and the distance, the
    // evaluations and the scatter follow A_effective.
    let used = report(&["--abstraction", "a_effective"]);
    assert_eq!(used, report(&["--abstraction", "a-effective"]));
    // The former name is still accepted.
    assert_eq!(used, report(&["--abstraction", "a_used"]));
    assert_eq!(used, report(&["--abstraction", "a-used"]));
    assert_eq!(
        used["meta"]["config"]["evaluation"]["abstraction"]["measure"],
        "a_effective"
    );
    let lib = find_package(&used, "lib");
    assert!((lib["metrics"]["a"].as_f64().unwrap() - 1.0 / 3.0).abs() < 1e-9);
    assert_eq!(lib["metrics"]["a_effective"], 1.0);
    assert_eq!(lib["metrics"]["d_prime"], 0.0);
    assert_eq!(lib["metrics"]["d"], 0.0);
    assert_eq!(lib["evaluation"]["a"], "abstract");
    assert_eq!(lib["evaluation"]["d_prime"], "good");
    assert_eq!(used["scatter"]["y"], "a_effective");
    assert_eq!(
        used["scatter"]["points"],
        serde_json::json!([
            { "number": 1, "x": 0.0, "y": 1.0, "evaluation": "good", "crates": ["lib"] },
            { "number": 2, "x": 1.0, "y": 0.0, "evaluation": "good", "crates": ["app"] },
        ])
    );
    assert_eq!(used["scatter"]["distance"]["mean"], 0.0);
    assert_eq!(used["scatter"]["distance"]["sigma"], 0.0);

    // The threshold checks read the same distance.
    cargo_bin_cmd!("cargo-anatomy")
        .args(["--d-prime-ge", "0.6"])
        .current_dir(dir.path())
        .assert()
        .failure();
    cargo_bin_cmd!("cargo-anatomy")
        .args(["--d-prime-ge", "0.6", "--abstraction", "a_effective"])
        .current_dir(dir.path())
        .assert()
        .success();

    // The diagram labels name the measure they show.
    let mermaid = stdout(&["-o", "mermaid"]);
    assert!(mermaid.contains("a=0.33 i=0.00 d'=0.67<br/>A=Mixed H=Low I=Stable D'=Painful"));
    let mermaid = stdout(&["-o", "mermaid", "--abstraction", "a_effective"]);
    assert!(mermaid.contains(
        "a_effective=1.00 i=0.00 d'=0.00<br/>A_effective=Abstract H=Low I=Stable D'=Good"
    ));

    let svg = stdout(&["-o", "svg", "--abstraction", "a_effective"]);
    assert!(svg.contains("<title>1: lib\nI=0.00 A_effective=1.00 good</title>"));
    assert!(svg.contains("main sequence (A_effective + I = 1)"));

    // The config selects the measure too, and the command line wins over it.
    std::fs::write(
        dir.path().join(".anatomy.toml"),
        "[evaluation.abstraction]\nmeasure = \"a_effective\"\n",
    )
    .unwrap();
    assert_eq!(report(&[]), used);
    assert_eq!(report(&["--abstraction", "a"]), offered);
    std::fs::write(
        dir.path().join(".anatomy.toml"),
        "[evaluation.abstraction]\nmeasure = \"a_used\"\n",
    )
    .unwrap();
    assert_eq!(report(&[]), used);
    std::fs::write(
        dir.path().join(".anatomy.toml"),
        "[evaluation.abstraction]\nmeasure = \"i\"\n",
    )
    .unwrap();
    let err = cargo_bin_cmd!("cargo-anatomy")
        .current_dir(dir.path())
        .assert()
        .failure()
        .get_output()
        .stderr
        .clone();
    assert!(String::from_utf8_lossy(&err).contains("failed to parse config"));
    std::fs::remove_file(dir.path().join(".anatomy.toml")).unwrap();

    let err = cargo_bin_cmd!("cargo-anatomy")
        .args(["--abstraction", "i"])
        .current_dir(dir.path())
        .assert()
        .failure()
        .get_output()
        .stderr
        .clone();
    assert!(String::from_utf8_lossy(&err).contains("possible values: a, a_effective"));
}
