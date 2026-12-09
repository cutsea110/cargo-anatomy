//! The scatter of instability against abstraction: its data, which is part of
//! the JSON and YAML output, and the SVG drawn from that data alone.
use cargo_anatomy::{CrateKind, DistanceEval, Metrics};
use serde::Serialize;
use std::collections::BTreeMap;
use std::fmt::Write;

/// Everything the scatter shows. `svg` reads nothing else.
#[derive(Serialize)]
pub(crate) struct Scatter {
    /// The metric on the horizontal axis.
    x: &'static str,
    /// The metric on the vertical axis.
    y: &'static str,
    /// How the workspace members lie around the main sequence.
    distance: Distance,
    /// The analyzed packages, one point per place.
    points: Vec<Point>,
}

/// Statistics of the signed distance `a + i - 1` over the workspace members.
#[derive(Serialize)]
struct Distance {
    /// Number of workspace members measured.
    n: usize,
    /// Mean signed distance: below zero leans to the zone of pain, above to
    /// the zone of uselessness.
    mean: f64,
    /// Root mean square of the signed distance, so it is measured from the
    /// main sequence and is the distance of the Z=1 lines.
    sigma: f64,
}

/// The packages that share a place, to two decimals.
#[derive(Serialize)]
struct Point {
    /// Number of the point in the picture, from 1.
    number: usize,
    /// Instability, rounded to two decimals.
    i: f64,
    /// Abstraction, rounded to two decimals.
    a: f64,
    /// Evaluation of the distance; of the farthest package when they differ.
    evaluation: DistanceEval,
    /// Names of the packages at this point, sorted.
    crates: Vec<String>,
}

/// One analyzed package as the scatter needs it.
pub(crate) struct Sample<'a> {
    pub(crate) name: &'a str,
    pub(crate) metrics: &'a Metrics,
    pub(crate) evaluation: &'a DistanceEval,
    pub(crate) kind: CrateKind,
}

pub(crate) fn build<'a>(samples: impl IntoIterator<Item = Sample<'a>>) -> Scatter {
    let mut places: BTreeMap<(i64, i64), Vec<Sample<'a>>> = BTreeMap::new();
    let (mut n, mut sum, mut squares) = (0usize, 0.0, 0.0);
    for sample in samples {
        let metrics = sample.metrics;
        if sample.kind == CrateKind::Workspace {
            let signed = metrics.a + metrics.i - 1.0;
            n += 1;
            sum += signed;
            squares += signed * signed;
        }
        let place = (
            (metrics.i * 100.0).round() as i64,
            (metrics.a * 100.0).round() as i64,
        );
        places.entry(place).or_default().push(sample);
    }
    let count = n.max(1) as f64;
    let points = places
        .into_iter()
        .enumerate()
        .map(|(index, ((i, a), members))| {
            let farthest = members
                .iter()
                .max_by(|l, r| l.metrics.d_prime.total_cmp(&r.metrics.d_prime))
                .expect("a place holds at least one package");
            let evaluation = farthest.evaluation.clone();
            let mut crates: Vec<String> = members.iter().map(|m| m.name.to_string()).collect();
            crates.sort();
            Point {
                number: index + 1,
                i: i as f64 / 100.0,
                a: a as f64 / 100.0,
                evaluation,
                crates,
            }
        })
        .collect();
    Scatter {
        x: "i",
        y: "a",
        distance: Distance {
            n,
            mean: sum / count,
            sigma: (squares / count).sqrt(),
        },
        points,
    }
}

/// Side of the plot. Both axes run from 0 to 1 at the same scale, so the main
/// sequence is a true diagonal.
const PLOT: f64 = 520.0;
const LEFT: f64 = 64.0;
const TOP: f64 = 44.0;
/// Width kept for the legend to the right of the plot.
const LEGEND: f64 = 190.0;
/// Height of a row of the key that names the points.
const ROW: f64 = 14.0;
/// Estimated width of a character of the 11px key.
const CHAR: f64 = 6.3;

const INK: &str = "#191919";
const INK2: &str = "#666666";
const GRID: &str = "#e7e7e7";
const AXIS: &str = "#c2c2c2";
const LINE: &str = "#8a8a8a";

fn px(i: f64, a: f64) -> (f64, f64) {
    (LEFT + i * PLOT, TOP + (1.0 - a) * PLOT)
}

fn label(evaluation: &DistanceEval) -> &'static str {
    match evaluation {
        DistanceEval::Good => "good",
        DistanceEval::Balanced => "balanced",
        DistanceEval::Painful => "painful",
        DistanceEval::Useless => "useless",
    }
}

fn colour(evaluation: &DistanceEval) -> &'static str {
    match evaluation {
        DistanceEval::Good => "#0aac23",
        DistanceEval::Balanced => "#7a7a7a",
        DistanceEval::Painful => "#dc3c3d",
        DistanceEval::Useless => "#f18a59",
    }
}

/// A marker whose shape repeats what its colour says.
fn marker(evaluation: &DistanceEval, x: f64, y: f64, r: f64) -> String {
    let shape = match evaluation {
        DistanceEval::Good => format!(r#"<circle cx="{x:.1}" cy="{y:.1}" r="{r:.1}"/>"#),
        DistanceEval::Balanced => format!(
            r#"<rect x="{:.1}" y="{:.1}" width="{:.1}" height="{:.1}" rx="1.5"/>"#,
            x - r,
            y - r,
            2.0 * r,
            2.0 * r
        ),
        DistanceEval::Painful => {
            let h = r * 1.25;
            format!(
                r#"<path d="M{x:.1} {:.1} L{:.1} {:.1} L{:.1} {:.1} Z"/>"#,
                y - h,
                x + h,
                y + h * 0.8,
                x - h,
                y + h * 0.8
            )
        }
        DistanceEval::Useless => {
            let h = r * 1.3;
            format!(
                r#"<path d="M{x:.1} {:.1} L{:.1} {y:.1} L{x:.1} {:.1} L{:.1} {y:.1} Z"/>"#,
                y - h,
                x + h,
                y + h,
                x - h
            )
        }
    };
    format!(
        r##"<g fill="{}" stroke="#ffffff" stroke-width="2">{shape}</g>"##,
        colour(evaluation)
    )
}

fn radius(point: &Point) -> f64 {
    (4.5 + 1.2 * (point.crates.len() as f64 - 1.0)).min(9.5)
}

type Rect = (f64, f64, f64, f64);

fn overlaps(a: &Rect, b: &Rect) -> bool {
    a.0 < b.2 && b.0 < a.2 && a.1 < b.3 && b.1 < a.3
}

/// Puts each point's number where it hits no marker and no other number.
/// Returns the centre of each number and whether it needs a leader line.
fn place_labels(points: &[Point]) -> Vec<(f64, f64, bool)> {
    const DIRECTIONS: [(f64, f64); 8] = [
        (1.0, -1.0),
        (-1.0, -1.0),
        (0.0, -1.2),
        (1.0, 1.0),
        (-1.0, 1.0),
        (0.0, 1.2),
        (1.4, 0.0),
        (-1.4, 0.0),
    ];
    let mut taken: Vec<Rect> = points
        .iter()
        .map(|point| {
            let (x, y) = px(point.i, point.a);
            let r = radius(point) + 2.0;
            (x - r, y - r, x + r, y + r)
        })
        .collect();
    let mut placed = Vec::with_capacity(points.len());
    for point in points {
        let (x, y) = px(point.i, point.a);
        let r = radius(point);
        let (w, h) = (6.2 * point.number.to_string().len() as f64 + 2.0, 11.0);
        let rect = |cx: f64, cy: f64| (cx - w / 2.0, cy - h / 2.0, cx + w / 2.0, cy + h / 2.0);
        let free = [3.0, 14.0, 26.0, 38.0].into_iter().find_map(|gap| {
            let dist = r + gap;
            DIRECTIONS.into_iter().find_map(|(dx, dy)| {
                let cx = x + dx * (dist * 0.75 + w / 2.0);
                let cy = y + dy * (dist * 0.75 + h / 2.0);
                let rect = rect(cx, cy);
                let inside = rect.0 >= LEFT - 30.0
                    && rect.2 <= LEFT + PLOT + 30.0
                    && rect.1 >= TOP - 20.0
                    && rect.3 <= TOP + PLOT + 2.0;
                (inside && !taken.iter().any(|other| overlaps(&rect, other))).then_some((
                    cx,
                    cy,
                    gap > 3.0,
                ))
            })
        });
        // Nowhere free: accept the overlap right beside the marker.
        let (cx, cy, far) = free.unwrap_or((x + r + 3.0 + w / 2.0, y - r - 3.0 - h / 2.0, false));
        taken.push(rect(cx, cy));
        placed.push((cx, cy, far));
    }
    placed
}

fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}

/// The key that names the points, as columns of `(number, name)` rows no
/// taller than the plot. The number is given on a point's first row only.
fn key_columns(points: &[Point]) -> Vec<Vec<(Option<usize>, &str)>> {
    let rows = points.iter().flat_map(|point| {
        point
            .crates
            .iter()
            .enumerate()
            .map(|(index, name)| ((index == 0).then_some(point.number), name.as_str()))
    });
    let per_column = (PLOT / ROW) as usize;
    let mut columns: Vec<Vec<(Option<usize>, &str)>> = Vec::new();
    for row in rows {
        match columns.last_mut() {
            Some(column) if column.len() < per_column => column.push(row),
            _ => columns.push(vec![row]),
        }
    }
    columns
}

/// Draws the scatter as a standalone SVG document.
pub(crate) fn svg(scatter: &Scatter) -> String {
    let points = &scatter.points;
    let labels = place_labels(points);
    let columns = key_columns(points);
    let number_width = CHAR * points.len().to_string().len() as f64 + 8.0;
    let column_widths: Vec<f64> = columns
        .iter()
        .map(|column| {
            let longest = column
                .iter()
                .map(|(_, name)| name.chars().count())
                .max()
                .unwrap_or(0);
            number_width + CHAR * longest as f64 + 20.0
        })
        .collect();
    let key_left = LEFT + PLOT + 24.0 + LEGEND;
    let width = key_left + column_widths.iter().sum::<f64>();
    let height = TOP + PLOT + 56.0;
    let mut o = String::new();
    let _ = writeln!(
        o,
        r#"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {width:.0} {height:.0}" width="{width:.0}" height="{height:.0}" role="img" aria-label="Instability and abstraction of each package" font-family="system-ui, -apple-system, 'Segoe UI', sans-serif">"#
    );
    let _ = writeln!(
        o,
        r##"<rect fill="#ffffff" width="{width:.0}" height="{height:.0}"/>"##
    );
    let _ = writeln!(
        o,
        r#"<text fill="{INK}" font-size="14" font-weight="600" x="{LEFT}" y="24">Instability and abstraction of each package</text>"#
    );
    for tick in (0..=10).step_by(2) {
        let v = tick as f64 / 10.0;
        let (x, y) = px(v, v);
        let (bottom, right) = (TOP + PLOT, LEFT + PLOT);
        let _ = writeln!(
            o,
            r#"<line stroke="{GRID}" x1="{x:.1}" y1="{TOP}" x2="{x:.1}" y2="{bottom}"/>"#
        );
        let _ = writeln!(
            o,
            r#"<line stroke="{GRID}" x1="{LEFT}" y1="{y:.1}" x2="{right}" y2="{y:.1}"/>"#
        );
        let _ = writeln!(
            o,
            r#"<text fill="{INK2}" font-size="11" text-anchor="middle" x="{x:.1}" y="{:.1}">{v:.1}</text>"#,
            bottom + 18.0
        );
        let _ = writeln!(
            o,
            r#"<text fill="{INK2}" font-size="11" text-anchor="end" x="{:.1}" y="{:.1}">{v:.1}</text>"#,
            LEFT - 10.0,
            y + 4.0
        );
    }
    let _ = writeln!(
        o,
        r#"<rect fill="none" stroke="{AXIS}" x="{LEFT}" y="{TOP}" width="{PLOT}" height="{PLOT}"/>"#
    );
    let ((x0, y0), (x1, y1)) = (px(0.0, 1.0), px(1.0, 0.0));
    let _ = writeln!(
        o,
        r##"<line stroke="#6b6b6b" stroke-width="1.5" x1="{x0}" y1="{y0}" x2="{x1}" y2="{y1}"/>"##
    );
    // Control limits: lines Z times sigma off the main sequence.
    let sigma = scatter.distance.sigma;
    for z in [1.0, 2.0] {
        for k in [z * sigma, -z * sigma] {
            if !(0.02 < k.abs() && k.abs() < 0.98) {
                continue;
            }
            // A = 1 - I + k, cut to the square.
            let ((xa, ya), (xb, yb)) = if k > 0.0 {
                (px(k, 1.0), px(1.0, k))
            } else {
                (px(0.0, 1.0 + k), px(1.0 + k, 0.0))
            };
            let dash = if z == 1.0 { "6 4" } else { "2 4" };
            let _ = writeln!(
                o,
                r#"<line stroke="{LINE}" stroke-dasharray="{dash}" x1="{xa:.1}" y1="{ya:.1}" x2="{xb:.1}" y2="{yb:.1}"/>"#
            );
            let (dx, dy, sign) = if k < 0.0 {
                (12.0, 4.0, "−")
            } else {
                (2.0, 24.0, "+")
            };
            let _ = writeln!(
                o,
                r#"<text fill="{INK2}" font-size="10" transform="translate({:.1} {:.1}) rotate(45)">Z={sign}{z:.0}</text>"#,
                xa + dx,
                ya + dy
            );
        }
    }
    let (zx, zy) = px(0.02, 0.56);
    let _ = writeln!(
        o,
        r#"<text fill="{LINE}" font-size="11" x="{zx:.1}" y="{zy:.1}">↙ Zone of Pain</text>"#
    );
    let (zx, zy) = px(0.97, 0.95);
    let _ = writeln!(
        o,
        r#"<text fill="{LINE}" font-size="11" text-anchor="end" x="{zx:.1}" y="{zy:.1}">Zone of Uselessness ↗</text>"#
    );
    let _ = writeln!(
        o,
        r#"<text fill="{INK}" font-size="12" text-anchor="middle" x="{:.1}" y="{:.1}">Instability I = Ce / (Ca + Ce)</text>"#,
        LEFT + PLOT / 2.0,
        TOP + PLOT + 42.0
    );
    let _ = writeln!(
        o,
        r#"<text fill="{INK}" font-size="12" text-anchor="middle" transform="translate(18 {:.1}) rotate(-90)">Abstraction A = traits / N</text>"#,
        TOP + PLOT / 2.0
    );
    // Draw the big (shared) points first, so a small one beside them stays on top.
    let mut order: Vec<usize> = (0..points.len()).collect();
    order.sort_by_key(|&index| std::cmp::Reverse(points[index].crates.len()));
    for index in order {
        let point = &points[index];
        let (x, y) = px(point.i, point.a);
        let (lx, ly, far) = labels[index];
        let names: Vec<String> = point.crates.iter().map(|name| escape(name)).collect();
        let _ = writeln!(
            o,
            "<g>\n<title>{}: {}\nI={:.2} A={:.2} {}</title>",
            point.number,
            names.join(", "),
            point.i,
            point.a,
            label(&point.evaluation)
        );
        if far {
            let _ = writeln!(
                o,
                r#"<line stroke="{AXIS}" x1="{x:.1}" y1="{y:.1}" x2="{lx:.1}" y2="{ly:.1}"/>"#
            );
        }
        let _ = writeln!(o, "{}", marker(&point.evaluation, x, y, radius(point)));
        let _ = writeln!(o, "</g>");
    }
    // The numbers go on top of every marker.
    for (point, (lx, ly, _)) in points.iter().zip(&labels) {
        let _ = writeln!(
            o,
            r#"<text fill="{INK}" font-size="10" text-anchor="middle" x="{lx:.1}" y="{:.1}">{}</text>"#,
            ly + 3.5,
            point.number
        );
    }
    let lx = LEFT + PLOT + 24.0;
    let mut ly = TOP + 12.0;
    let _ = writeln!(
        o,
        r#"<text fill="{INK2}" font-size="11" x="{:.1}" y="{:.1}">D′ evaluation</text>"#,
        lx - 6.0,
        ly
    );
    ly += 18.0;
    for evaluation in [
        DistanceEval::Good,
        DistanceEval::Balanced,
        DistanceEval::Painful,
        DistanceEval::Useless,
    ] {
        let _ = writeln!(o, "{}", marker(&evaluation, lx, ly, 5.0));
        let _ = writeln!(
            o,
            r#"<text fill="{INK}" font-size="12" x="{:.1}" y="{:.1}">{}</text>"#,
            lx + 14.0,
            ly + 4.0,
            label(&evaluation)
        );
        ly += 22.0;
    }
    ly += 12.0;
    for (dash, text) in [
        (
            r##"stroke="#6b6b6b" stroke-width="1.5""##.to_string(),
            "main sequence (A + I = 1)".to_string(),
        ),
        (
            format!(r#"stroke="{LINE}" stroke-dasharray="6 4""#),
            format!("Z=±1 (σ = {sigma:.2})"),
        ),
        (
            format!(r#"stroke="{LINE}" stroke-dasharray="2 4""#),
            "Z=±2".to_string(),
        ),
    ] {
        let _ = writeln!(
            o,
            r#"<line {dash} x1="{:.1}" y1="{ly:.1}" x2="{:.1}" y2="{ly:.1}"/>"#,
            lx - 6.0,
            lx + 16.0
        );
        let _ = writeln!(
            o,
            r#"<text fill="{INK2}" font-size="11" x="{:.1}" y="{:.1}">{text}</text>"#,
            lx + 22.0,
            ly + 4.0
        );
        ly += 18.0;
    }
    ly += 12.0;
    for text in [
        "σ: root mean square of A + I − 1".to_string(),
        format!(
            "over {} workspace package{}",
            scatter.distance.n,
            if scatter.distance.n == 1 { "" } else { "s" }
        ),
        format!("mean of A + I − 1: {:+.2}", scatter.distance.mean),
        String::new(),
        "A larger mark is several".to_string(),
        "packages at one place.".to_string(),
    ] {
        let _ = writeln!(
            o,
            r#"<text fill="{INK2}" font-size="11" x="{:.1}" y="{ly:.1}">{text}</text>"#,
            lx - 6.0
        );
        ly += 15.0;
    }
    let mut column_left = key_left;
    for (column, column_width) in columns.iter().zip(&column_widths) {
        for (row, (number, name)) in column.iter().enumerate() {
            let y = TOP + 12.0 + row as f64 * ROW;
            if let Some(number) = number {
                let _ = writeln!(
                    o,
                    r#"<text fill="{INK}" font-size="11" text-anchor="end" x="{:.1}" y="{y:.1}">{number}</text>"#,
                    column_left + number_width - 8.0
                );
            }
            let _ = writeln!(
                o,
                r#"<text fill="{INK2}" font-size="11" x="{:.1}" y="{y:.1}">{}</text>"#,
                column_left + number_width,
                escape(name)
            );
        }
        column_left += column_width;
    }
    o.push_str("</svg>");
    o
}

#[cfg(test)]
mod tests {
    use super::{build, key_columns, place_labels, svg, Sample, Scatter, PLOT, ROW};
    use cargo_anatomy::{CrateKind, DistanceEval, Metrics};

    fn metrics(i: f64, a: f64) -> Metrics {
        Metrics {
            r: 0,
            n: 1,
            h: 1.0,
            ca: 0,
            ce: 0,
            a,
            a_used: a,
            i,
            d: (a + i - 1.0).abs() / 2f64.sqrt(),
            d_prime: (a + i - 1.0).abs(),
        }
    }

    fn scatter(crates: &[(&str, f64, f64, DistanceEval, CrateKind)]) -> Scatter {
        let all: Vec<Metrics> = crates.iter().map(|c| metrics(c.1, c.2)).collect();
        build(crates.iter().zip(&all).map(|(c, metrics)| Sample {
            name: c.0,
            metrics,
            evaluation: &c.3,
            kind: c.4,
        }))
    }

    #[test]
    fn packages_at_one_place_share_a_point() {
        let s = scatter(&[
            ("b", 1.0, 0.0, DistanceEval::Good, CrateKind::Workspace),
            ("c", 0.0, 0.0, DistanceEval::Painful, CrateKind::Workspace),
            ("a", 0.999, 0.001, DistanceEval::Good, CrateKind::Workspace),
        ]);
        assert_eq!(s.points.len(), 2);
        assert_eq!((s.points[0].number, s.points[0].i), (1, 0.0));
        assert_eq!(s.points[0].crates, ["c"]);
        assert_eq!((s.points[1].number, s.points[1].i), (2, 1.0));
        assert_eq!(s.points[1].crates, ["a", "b"]);
    }

    #[test]
    fn shared_point_takes_the_evaluation_of_the_farthest_package() {
        let s = scatter(&[
            (
                "near",
                0.404,
                0.0,
                DistanceEval::Balanced,
                CrateKind::Workspace,
            ),
            (
                "far",
                0.396,
                0.0,
                DistanceEval::Painful,
                CrateKind::Workspace,
            ),
        ]);
        assert_eq!(s.points.len(), 1);
        assert!(matches!(s.points[0].evaluation, DistanceEval::Painful));
    }

    #[test]
    fn sigma_is_measured_from_the_main_sequence_over_workspace_members() {
        let s = scatter(&[
            (
                "pain",
                0.0,
                0.0,
                DistanceEval::Painful,
                CrateKind::Workspace,
            ),
            (
                "mid",
                0.0,
                0.5,
                DistanceEval::Balanced,
                CrateKind::Workspace,
            ),
            ("ext", 1.0, 1.0, DistanceEval::Useless, CrateKind::External),
        ]);
        assert_eq!(s.distance.n, 2);
        assert!((s.distance.mean + 0.75).abs() < 1e-9);
        assert!((s.distance.sigma - (0.625f64).sqrt()).abs() < 1e-9);
        // The external package is still drawn.
        assert_eq!(s.points.len(), 3);
    }

    #[test]
    fn empty_scatter_has_finite_statistics_and_draws() {
        let s = scatter(&[]);
        assert_eq!(
            (s.distance.n, s.distance.mean, s.distance.sigma),
            (0, 0.0, 0.0)
        );
        let out = svg(&s);
        assert!(out.starts_with("<svg ") && out.ends_with("</svg>"));
        assert!(!out.contains("Z=+1"));
        assert!(out.contains("over 0 workspace packages"));
    }

    #[test]
    fn svg_draws_control_limits_markers_and_an_escaped_key() {
        let s = scatter(&[
            (
                "a<b>&\"c",
                0.0,
                0.0,
                DistanceEval::Painful,
                CrateKind::Workspace,
            ),
            ("good", 0.5, 0.5, DistanceEval::Good, CrateKind::Workspace),
            (
                "bal",
                0.5,
                0.0,
                DistanceEval::Balanced,
                CrateKind::Workspace,
            ),
            ("use", 1.0, 1.0, DistanceEval::Useless, CrateKind::Workspace),
        ]);
        let out = svg(&s);
        // sigma = sqrt((1 + 0 + 0.25 + 1) / 4) = 0.75: Z=1 is drawn, Z=2 is outside the square.
        assert!(out.contains("Z=±1 (σ = 0.75)"));
        assert!(out.contains(">Z=+1<") && out.contains(">Z=−1<"));
        assert!(!out.contains(">Z=+2<"));
        assert!(out.contains("a&lt;b&gt;&amp;&quot;c"));
        assert!(!out.contains("a<b>"));
        assert!(out.contains("over 4 workspace packages"));
        for colour in ["#0aac23", "#7a7a7a", "#dc3c3d", "#f18a59"] {
            assert!(
                out.matches(colour).count() >= 2,
                "{colour} marks a point and the legend"
            );
        }
    }

    #[test]
    fn one_workspace_package_is_singular() {
        let s = scatter(&[("only", 0.5, 0.5, DistanceEval::Good, CrateKind::Workspace)]);
        assert!(svg(&s).contains("over 1 workspace package<"));
    }

    #[test]
    fn crowded_labels_move_away_and_fall_back_when_nothing_is_free() {
        let crates: Vec<(String, f64, f64)> = (0..30)
            .flat_map(|x| (0..30).map(move |y| (x, y)))
            .map(|(x, y)| (format!("c{x}_{y}"), x as f64 * 0.01, y as f64 * 0.01))
            .collect();
        let all: Vec<Metrics> = crates.iter().map(|c| metrics(c.1, c.2)).collect();
        let s = build(crates.iter().zip(&all).map(|(c, metrics)| Sample {
            name: &c.0,
            metrics,
            evaluation: &DistanceEval::Painful,
            kind: CrateKind::Workspace,
        }));
        let labels = place_labels(&s.points);
        assert_eq!(labels.len(), 900);
        assert!(
            labels.iter().any(|label| label.2),
            "some numbers need a leader line"
        );
        let out = svg(&s);
        assert!(out.contains(r##"<line stroke="#c2c2c2" x1="##));
        // The key wraps into columns no taller than the plot.
        let columns = key_columns(&s.points);
        let per_column = (PLOT / ROW) as usize;
        assert_eq!(columns.len(), 900usize.div_ceil(per_column));
        assert!(columns.iter().all(|column| column.len() <= per_column));
    }

    #[test]
    fn key_numbers_only_the_first_package_of_a_point() {
        let s = scatter(&[
            ("a", 0.0, 0.0, DistanceEval::Painful, CrateKind::Workspace),
            ("b", 0.0, 0.0, DistanceEval::Painful, CrateKind::Workspace),
            ("c", 1.0, 0.0, DistanceEval::Good, CrateKind::Workspace),
        ]);
        assert_eq!(
            key_columns(&s.points),
            [vec![(Some(1), "a"), (None, "b"), (Some(2), "c")]]
        );
    }
}
