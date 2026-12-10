# Output Format Schema

This document describes the JSON/YAML output produced by `cargo anatomy`.
When using `-o dot`, the tool outputs a Graphviz DOT graph instead which is not detailed here. The `-o mermaid` option similarly emits a Mermaid diagram, and `-o svg` draws the `scatter` section as an SVG image.
The command prints a single object with four sections:

```json
{
  "meta": { ... },
  "crates": [ { "crate_name": "pkg", ... } ],
  "scatter": { "x": "i", "y": "a", "distance": { ... }, "points": [ ... ] },
  "warnings": { "dependency_cycles": [] }
}
```

The `crates` array contains an entry for each analyzed crate. Each entry always
includes the package name in the `crate_name` field, its computed metrics and the
evaluation labels. Packages that share a name are qualified with the version
and, when needed, a source number. The `-a` flag adds a `details` object with
class and dependency information. The `warnings` object aggregates workspace wide
notices such as detected dependency cycles.

The `meta` object records the version of `cargo-anatomy`, the compiler host
used during analysis and the configuration values for the run.
`meta.cargo-anatomy.target` reports the host as `os/architecture` from `RUSTC`
or `rustc`. If host detection fails, analysis falls back to the platform
`cargo-anatomy` was built for and the value reports that platform. Cargo and
symbol diagrams include the full compiler host tuple in a comment, or the same
fallback platform.

## Metrics Object

| Field   | Description |
|---------|-------------|
| `n`     | Number of `struct`, `enum`, `trait` and `type` definitions and free functions. |
| `r`     | Number of distinct relationships between counted definitions in the same crate. |
| `h`     | Relational cohesion, calculated as `(R + 1) / N`. |
| `ca`    | Number of distinct counted definitions in other analyzed packages that depend on a counted definition here. |
| `ce`    | Number of distinct counted definitions here that depend on a counted definition in another analyzed package. |
| `a`     | Abstraction ratio, calculated as the number of traits divided by `N`. |
| `a_effective` | Effective abstraction, abstraction as dependents use it: of the incoming dependencies (pairs of a counted definition in another analyzed package and the counted definition here it depends on), the share whose target is a trait. Equals `a` when nothing depends on the package. |
| `i`     | Instability: `Ce / (Ce + Ca)`. |
| `d`     | Distance from the main sequence: `|A + I - 1| / sqrt(2)`, where `A` is the measure of abstraction in use (see below). |
| `d_prime` | Normalized distance from the main sequence: `|A + I - 1|`, with the same measure. |

The measure of abstraction in use is `a` by default and `a_effective` with
`--abstraction a_effective` or `measure = "a_effective"` under `[evaluation.abstraction]`
in the configuration. It decides `d`, `d_prime`, the `a` and `d_prime`
evaluations, the threshold checks, the diagram labels and the `scatter`
object. `a` and `a_effective` themselves are reported either way, and
`meta.config.evaluation.abstraction.measure` records the measure used.

## Evaluation Object

The results also include qualitative labels derived from the metrics:

| Field | Description |
|-------|-------------|
| `a` | "abstract", "mixed" or "concrete" depending on the measure of abstraction in use. |
| `h` | "high" or "low" relational cohesion. |
| `i` | "stable", "moderate" or "unstable" based on instability. |
| `d_prime` | "good", "balanced", "painful" or "useless" depending on the normalized distance. |

## Scatter Object

The `scatter` object holds the scatter of instability against abstraction. It
is everything `-o svg` draws: the SVG output is made from this object alone.

| Field | Description |
|-------|-------------|
| `x` | Metric on the horizontal axis, `i`. |
| `y` | Measure of abstraction on the vertical axis, the one in use: `a` or `a_effective`. |
| `distance` | How the workspace members lie around the main sequence, see below. |
| `points` | One entry per place in the scatter, ordered by `x`, then `y`. |

The places, the evaluations and the statistics follow the measure of
abstraction in use, written `y` below, like the `d`, `d_prime` and `evaluation`
of each crate.

`distance` describes the signed distance `y + i - 1`, which is negative on the
side of the zone of pain and positive on the side of the zone of uselessness.
Only workspace members are measured, so `-x` does not change it.

| Field | Description |
|-------|-------------|
| `n` | Number of workspace members measured. |
| `mean` | Mean signed distance. It shows which side the workspace leans to. |
| `sigma` | Standard deviation of the signed distance about `mean`, with `n` as the divisor. `-o svg` uses it as the unit of the Z lines and draws them at `±sigma` and `±2 sigma` from the main sequence. |

Each point stands for the analyzed packages, external ones included, whose
instability and abstraction are equal to two decimals.

| Field | Description |
|-------|-------------|
| `number` | Number of the point in the picture, starting at 1. |
| `x`, `y` | Instability and the chosen measure of abstraction, rounded to two decimals. |
| `evaluation` | "good", "balanced", "painful" or "useless" for the distance `|y + i - 1|`, with the distance thresholds of the configuration. It is the `d_prime` evaluation of the packages. If rounding joined packages with different evaluations, that of the package farthest from the main sequence. |
| `crates` | Names of the packages at the point, sorted. |

## Details Object

When running with `-a` a `details` object is emitted containing:

- `kind` – either `Workspace` or `External`.
- `classes` – list of types, free functions and macros.
- `internal_depends_on` – each source symbol and the symbols it depends on within its package.
- `internal_depended_by` – each target symbol and the symbols in its package that depend on it.
- `external_depends_on` – each source symbol and its dependencies grouped by destination crate.
- `external_depended_by` – each target symbol and its dependents grouped by source crate.

Each class object has a `name` and a `kind`. Names are qualified by module or
target when needed to distinguish definitions. The `kind` is `Struct`, `Enum`,
`Trait`, `TypeAlias`, `Function` or `Macro`. The detail maps may also include
constants and statics. The five kinds listed under `n` contribute to `r`, `ca`
and `ce`. Method dependencies belong to the owning type.

A dependency map identifies each package by the Rust crate name of its primary
target. If multiple packages have the same crate name, the map key adds `@<package>`, with the
package version and source number where required to distinguish packages.

## Example

The following is a shortened example after running `cargo anatomy -a | jq`:

```json
{
  "meta": {
    "cargo-anatomy": { "version": "0.7.0", "target": "linux/x86_64" },
    "config": {
      "evaluation": {
        "abstraction": { "abstract_min": 0.7, "concrete_max": 0.3, "measure": "a" },
        "cohesion": { "high_gt": 1.0 },
        "instability": { "unstable_min": 0.7, "stable_max": 0.3 },
        "distance": { "good_max": 0.4, "bad_min": 0.6 }
      }
    }
  },
  "crates": [
    {
      "crate_name": "my_crate",
      "metrics": {
        "n": 3,
        "r": 1,
        "h": 0.67,
        "ca": 0,
        "ce": 1,
        "a": 0.33,
        "a_effective": 0.33,
        "i": 1.0,
        "d": 0.24,
        "d_prime": 0.34
      },
      "evaluation": {
        "a": "mixed",
        "h": "low",
        "i": "unstable",
        "d_prime": "good"
      },
      "details": {
        "kind": "Workspace",
        "classes": [
          { "name": "Foo", "kind": "Struct" },
          { "name": "Bar", "kind": "Struct" },
          { "name": "MyTrait", "kind": "Trait" }
        ]
      }
    }
  ],
  "scatter": {
    "x": "i",
    "y": "a",
    "distance": { "n": 1, "mean": 0.33, "sigma": 0.0 },
    "points": [
      { "number": 1, "x": 1.0, "y": 0.33, "evaluation": "good", "crates": ["my_crate"] }
    ]
  },
  "warnings": {
    "dependency_cycles": []
  }
}
```
