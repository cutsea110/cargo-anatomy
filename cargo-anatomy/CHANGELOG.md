# Changelog

All notable changes to this project will be documented in this file.

## [0.11.2] - 2026-12-15

### Added

- Mark explicit trait implementations with dashed arrows in expanded Mermaid
  and DOT diagrams.

## [0.11.1] - 2026-12-11

### Changed

- Group symbols by their defining modules in expanded Mermaid and DOT
  diagrams. Nested modules appear inside their parents, and packages with
  multiple Cargo targets group their symbols by target first.

## [0.11.0] - 2026-12-10

### Changed

- **Breaking:** Rename the `a_used` metric to `a_effective`, effective abstraction, the counterpart of the abstraction a package has of its own (`a`). `Metrics::a_used` is now `Metrics::a_effective`, `AbstractionMeasure::AUsed` is now `AbstractionMeasure::AEffective`, and the JSON and YAML output has `a_effective` where it had `a_used`: the key of the `metrics` object and the value of `scatter.y` and of `meta.config.evaluation.abstraction.measure`. The diagram labels show `a_effective=` and `A_effective=`, and the scatter names the measure `A_effective`.
- `--abstraction` and the config setting `measure` take `a_effective`. The former value `a_used` is deprecated and still accepted.

## [0.10.3] - 2026-12-10

### Fixed

- Count references in `anyhow::ensure!` conditions and in the operands of prelude assertions when their names are unambiguous.

## [0.10.2] - 2026-12-10

### Added

- Add `--abstraction <a|a_used>` and the config setting `measure` under `[evaluation.abstraction]` to choose what stands for abstraction. Everything that follows from it uses the chosen measure: `d`, `d_prime`, the `a` and `d_prime` evaluations, the `--d-prime-*` threshold checks, the diagram labels (which show `a_used=` and `A_used=` with `a_used`) and the scatter. `a` and `a_used` themselves are reported either way. The default is `a`, the command line wins over the config, and `meta.config.evaluation.abstraction.measure` records the measure used.

### Changed

- **Breaking:** Remove `--scatter-y`. Use `--abstraction`, which selects the measure for the scatter together with the rest of the output.
- **Breaking:** `AbstractionThresholds` has the new public field `measure`, and `meta.config.evaluation.abstraction` of the JSON and YAML output has the new required key `measure`.

## [0.10.1] - 2026-12-10

### Added

- Add `-o svg`, which draws the scatter of instability against abstraction as a standalone SVG image: one numbered mark per place with a key that names its packages, the main sequence, the `D'` evaluation as the shape and colour of each mark, and control limits at Z=±1 and Z=±2 around the main sequence.
- Add the `scatter` object to the JSON and YAML output. It holds everything `-o svg` draws: the points with their packages and evaluation, and the mean and standard deviation (`sigma`) of the signed distance `A + I - 1` over the workspace members. The Z=1 lines lie `sigma` from the main sequence.
- Add `--scatter-y <a|a_used>` to choose the measure of abstraction on the vertical axis of the scatter, in the `scatter` object and in `-o svg`. With `a_used`, the places, the statistics and the evaluation of each point follow the distance `|A used + I - 1|`. The default is `a`.

## [0.10.0] - 2026-12-09

### Added

- Add the `a_used` metric: abstraction as dependents use a package. Of the incoming dependencies, counted as pairs of a counted definition in another analyzed package and the counted definition here it depends on, it is the share whose target is a trait. `a` counts the abstractions a package offers and is the same in every workspace; `a_used` counts the ones its dependents hold on to and, like `i`, depends on the packages analyzed together. It equals `a` when nothing depends on the package. Evaluations, threshold checks and diagrams still use `a`.

### Changed

- **Breaking:** `Metrics` has the new public field `a_used`, and the `metrics` object of the JSON and YAML output has the new required key `a_used`.

## [0.9.2] - 2026-12-09

### Added

- Add `--focus=<CRATE1,CRATE2>` to narrow DOT and Mermaid diagrams to the selected packages. The diagram contains the focused packages, their direct dependencies and direct dependents in the selected `--graph` view, and only the edges with a focused package at one end. Focused nodes have a thicker border and a diagram comment records the focus. Metrics, evaluations and threshold checks still cover every analyzed package.

## [0.9.1] - 2026-12-08

### Changed

- Write the nodes and edges of DOT and Mermaid diagrams in an order chosen by a layered layout heuristic so that renderers start from a drawing with fewer edge crossings. The nodes, edges and labels are unchanged; only their order in the output differs, and the order now depends on the selected `--graph` view.

## [0.9.0] - 2026-12-08

### Changed

- **Breaking:** Count free functions alongside types in `N`, `R`, `Ca` and `Ce`. The derived metrics, evaluations, threshold checks and `types` diagram edge weights use the revised counts.
- **Breaking:** Include free functions in detailed `classes` output and `collect_defined` with the new `ClassKind::Function` variant.

### Fixed

- Resolve local pattern bindings within their Rust scopes so closure arguments, match arms and conditional or loop bindings do not create dependencies on same-named functions.
- Resolve unqualified patterns that refer to constants, unit structs and imported unit variants. References to unit structs and to the enums that own unit variants can increase `R`, `Ca` or `Ce`.

## [0.8.3] - 2026-12-08

### Fixed

- Report the platform `cargo-anatomy` was built for instead of `unknown` when the compiler host cannot be detected, matching the cfg values the analysis falls back to.
- Include `rustc` in the Docker image so `-x` and `--graph=cargo` can resolve dependencies and the compiler host is detected.

## [0.8.2] - 2026-12-08

### Added

- Show resolved direct Cargo dependencies or source symbol references in DOT and Mermaid diagrams with `--graph=cargo` and `--graph=symbols`.
- Expose `AnalysisHost`, `analyze_cargo_packages_for_host`, and `cargo_dependency_graph` for host-aware analysis in library callers.

### Changed

- Evaluate built-in cfg conditions using the compiler host detected via `RUSTC` or `rustc` and report that host in JSON, YAML and the new diagrams.
- Include external packages with `-x` only when a direct normal dependency applies to the compiler host.

## [0.8.1] - 2026-12-07

### Changed

- Limit `--include-external` and `--external-scope` to direct normal dependencies of workspace members.

### Fixed

- Parse bare callable trait objects in Rust 2015 and 2018 sources, and show line and column for syntax errors.
- Resolve same-named types and imports using their Rust module and target scopes.
- Use Cargo package identities and dependency aliases when resolving external references.
- Follow module declarations from Cargo target roots and honor production cfg conditions.
- Count unique classes on the dependent side of class relationships for both Ca and Ce.
- Return a failure for invalid output formats, thresholds and configuration files.

## [0.8.0] - 2026-11-16
### Changed
- **Breaking (library API):** the dependency map fields of `CrateDetail` (`internal_depends_on`, `internal_depended_by`, `external_depends_on`, `external_depended_by`) are now `BTreeMap` instead of `HashMap`.

### Fixed
- Output order is now deterministic across runs for all formats (JSON, YAML, Graphviz dot and Mermaid): classes, dependency maps, dependency lists and reported dependency cycles are sorted by name.

### Maintenance
- Replaced the deprecated `serde_yaml` with `serde_norway`.
- Upgraded `cargo_metadata` to 0.23, `syn` to 3 and `toml` to 1.2.
- Inherited `authors` from the workspace and removed redundant manifest entries (`homepage`, `[[bin]]`).

## [0.7.11] - 2026-11-10
### Maintenance
- Updated Docker base images to `rust:1.99-slim-trixie` and `gcr.io/distroless/cc-debian13`.

## [0.7.10] - 2026-11-10
### Maintenance
- Updated dependencies.

## [0.7.9] - 2026-10-25
### Maintenance
- Updated dependencies.

## [0.7.8] - 2026-10-17
### Maintenance
- Updated dependencies.

## [0.7.7] - 2026-09-13
### Maintenance
- Updated dependencies.

## [0.7.6] - 2026-09-04
### Maintenance
- Updated dependencies.

## [0.7.5] - 2026-07-31
### Maintenance
- Updated dependencies.

## [0.7.4] - 2026-07-07
### Fixed
- Broadened AST dependency detection for external workspace dependencies.
- Preserved original dependency symbols for aliased imports, module-qualified calls and associated calls.
- Corrected dependency path handling for functions, constants and re-exports.

## [0.7.3] - 2026-07-02
### Fixed
- Ignore self crate dependency edges when collecting package metrics.

### Maintenance
- Updated dependencies.

## [0.7.2] - 2026-05-29
### Maintenance
- cargo upgrade & update (2026-05-04)
- cargo update (2026-05-11)
- cargo upgrade & update (2026-05-15)
- cargo update (2026-05-29)

## [0.7.1] - 2026-04-12
### Maintenance
- Clarified `--external-scope` usage in the documentation, including comma-separated selectors.
- Added CLI coverage for comma-separated `--external-scope` package chains.

## [0.7.0] - 2026-03-03
### Added
- Added support for the `--external-scope` option.

## [0.6.8] - 2025-11-24
### Maintenance
- Routine maintenance release.

## [0.6.7] - 2025-11-17
### Maintenance
- Routine maintenance release.

## [0.6.6] - 2025-10-29
### Maintenance
- Routine maintenance release.

## [0.6.5] - 2025-10-18
### Fixed
- Corrected external dependency counting when metrics are accessed via re-exports.

### Maintenance
- Routine maintenance release.

## [0.6.4] - 2025-10-09
### Maintenance
- Routine maintenance release.

## [0.6.3] - 2025-09-10
### Maintenance
- Routine maintenance release.

## [0.6.2] - 2025-08-14
### Maintenance
- Routine maintenance release.

## [0.6.1] - 2025-08-13
### Maintenance
- Routine maintenance release.

## [0.7.0-alpha.0] - 2025-08-05
### Changed
- Pre-release version bump.

## [0.6.0] - 2025-07-31
### Added
- Type-level mermaid and Graphviz DOT output with crate filters.
- Function nodes included in Mermaid graphs.
- CLI thresholds configurable via `.anatomy.toml`.
### Changed
- Argument parsing switched to clap.
- Removed crate root nodes from graphs.
- Default configuration uses workspace `.anatomy.toml`.
### Fixed
- Correct handling when invoked as a cargo subcommand.

## [0.5.2] - 2025-07-23
### Fixed
- Improved workspace dependency detection for glob and macro imports.
- Resolved issues with type alias dependencies.

## [0.5.1] - 2025-07-22
### Fixed
- Correctly detect dependencies imported via module paths and aliases.

## [0.5.0] - 2025-07-21
### Added
- Configurable evaluation thresholds.
- `init` subcommand to generate a configuration template.
- Meta information in the JSON output, including the target triple.
### Changed
- Reorganized configuration documentation and clarified usage.
### Fixed
- Mermaid format now correctly inserts newlines.

## [0.4.0] - 2025-07-20
### Added
- Mermaid graph output format.
- Graphviz graph output format.
- CLI categories in the manifest for crates.io.
### Changed
- Graph edges are hidden unless `-a` is specified.
- Improved DOT output and couple counting.
### Fixed
- Documentation updates and internal refactoring.

## [0.3.0] - 2025-07-19
### Added
- Qualitative evaluation labels for metrics.
- Output schema now uses objects with `crate_name`, `metrics` and `evaluation` fields.
- File and line number information on errors.
- Evaluation criteria in help output.
- Expanded Docker usage documentation.

## [0.2.0] - 2025-07-18
### Added
- External dependency metrics.
- Output schema documentation with README link.
- Clarification of `-x` option impact.
- Project logo.

## [0.1.0] - 2025-07-16
### Added
- Initial release with workspace analysis metrics.
