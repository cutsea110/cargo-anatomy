//! Orders the nodes of a dependency graph so that a layered drawing has few
//! edge crossings.
//!
//! This follows the layered (Sugiyama) method: nodes are assigned to ranks,
//! edges spanning several ranks are split by virtual nodes, and each rank is
//! reordered by barycenter sweeps and adjacent swaps. Minimising crossings is
//! NP-hard, so the result is a heuristic.

use std::collections::BTreeSet;

/// Sweeps that fail to improve the best order before the search stops.
const PATIENCE: usize = 4;
/// Upper bound on sweeps, so the search ends even while it keeps improving.
const MAX_SWEEPS: usize = 24;

/// Returns the rank and the position within that rank of each of `count`
/// nodes. Rank 0 holds nodes that nothing depends on through a forward edge.
pub(crate) fn place(count: usize, edges: &BTreeSet<(usize, usize)>) -> Vec<(usize, usize)> {
    let ranks = ranks(count, edges);
    let mut layers = Layers::new(&ranks, edges);
    layers.reduce_crossings();
    ranks.into_iter().zip(layers.position).take(count).collect()
}

/// Ranks nodes by their longest path to a sink, ignoring edges that close a
/// cycle, so that every remaining edge points to a higher rank.
fn ranks(count: usize, edges: &BTreeSet<(usize, usize)>) -> Vec<usize> {
    let mut successors = vec![Vec::new(); count];
    for &(source, destination) in edges {
        if source != destination {
            successors[source].push(destination);
        }
    }
    let mut heights = vec![Height::Unvisited; count];
    for node in 0..count {
        height(node, &successors, &mut heights);
    }
    let heights: Vec<_> = heights
        .into_iter()
        .map(|height| match height {
            Height::Known(height) => height,
            Height::Unvisited | Height::Visiting => unreachable!("every node is visited"),
        })
        .collect();
    let tallest = heights.iter().copied().max().unwrap_or(0);
    heights.into_iter().map(|height| tallest - height).collect()
}

#[derive(Clone, Copy)]
enum Height {
    Unvisited,
    Visiting,
    Known(usize),
}

fn height(node: usize, successors: &[Vec<usize>], heights: &mut [Height]) -> Option<usize> {
    match heights[node] {
        Height::Known(height) => return Some(height),
        // The edge leading here closes a cycle.
        Height::Visiting => return None,
        Height::Unvisited => {}
    }
    heights[node] = Height::Visiting;
    let mut tallest = 0;
    for &successor in &successors[node] {
        if let Some(height) = height(successor, successors, heights) {
            tallest = tallest.max(height + 1);
        }
    }
    heights[node] = Height::Known(tallest);
    Some(tallest)
}

struct Layers {
    /// Node indices of each rank in drawing order. Indices past the real
    /// nodes are virtual nodes on edges that span several ranks.
    layers: Vec<Vec<usize>>,
    /// Neighbours of each node in the previous rank.
    up: Vec<Vec<usize>>,
    /// Neighbours of each node in the next rank.
    down: Vec<Vec<usize>>,
    position: Vec<usize>,
}

impl Layers {
    fn new(ranks: &[usize], edges: &BTreeSet<(usize, usize)>) -> Self {
        let mut node_ranks = ranks.to_vec();
        let mut up = vec![Vec::new(); ranks.len()];
        let mut down = vec![Vec::new(); ranks.len()];
        for &(source, destination) in edges {
            // Edges that close a cycle point to a lower or equal rank and are
            // left out of the layering.
            if ranks[source] >= ranks[destination] {
                continue;
            }
            let mut previous = source;
            for rank in ranks[source] + 1..ranks[destination] {
                let virtual_node = node_ranks.len();
                node_ranks.push(rank);
                up.push(vec![previous]);
                down.push(Vec::new());
                down[previous].push(virtual_node);
                previous = virtual_node;
            }
            down[previous].push(destination);
            up[destination].push(previous);
        }
        let mut layers = vec![Vec::new(); node_ranks.iter().max().map_or(0, |rank| rank + 1)];
        for (node, &rank) in node_ranks.iter().enumerate() {
            layers[rank].push(node);
        }
        let mut result = Self {
            layers,
            up,
            down,
            position: vec![0; node_ranks.len()],
        };
        result.index();
        result
    }

    fn index(&mut self) {
        for layer in &self.layers {
            for (position, &node) in layer.iter().enumerate() {
                self.position[node] = position;
            }
        }
    }

    /// Searches from several starting orders and keeps the one with the
    /// fewest crossings. Earlier starts win ties.
    fn reduce_crossings(&mut self) {
        let input = self.layers.clone();
        let reversed = input
            .iter()
            .map(|layer| layer.iter().rev().copied().collect())
            .collect();
        let mut best = input.clone();
        let mut fewest = self.crossings();
        for start in [input, self.depth_first_order(), reversed] {
            if fewest == 0 {
                break;
            }
            self.layers = start;
            self.index();
            let crossings = self.search();
            if crossings < fewest {
                fewest = crossings;
                best.clone_from(&self.layers);
            }
        }
        self.layers = best;
        self.index();
    }

    /// Orders each rank by a depth-first walk from the first rank, which keeps
    /// the nodes of one dependency chain close together.
    fn depth_first_order(&self) -> Vec<Vec<usize>> {
        let mut ranks = vec![0; self.position.len()];
        for (rank, layer) in self.layers.iter().enumerate() {
            for &node in layer {
                ranks[node] = rank;
            }
        }
        let mut layers = vec![Vec::new(); self.layers.len()];
        let mut visited = vec![false; self.position.len()];
        let mut pending: Vec<_> = self.layers.iter().flatten().rev().copied().collect();
        while let Some(node) = pending.pop() {
            if !std::mem::replace(&mut visited[node], true) {
                layers[ranks[node]].push(node);
                pending.extend(self.down[node].iter().rev());
            }
        }
        layers
    }

    /// Improves the current order and returns its number of crossings.
    fn search(&mut self) -> usize {
        let mut best = self.layers.clone();
        let mut fewest = self.crossings();
        let mut stale = 0;
        for sweep in 0..MAX_SWEEPS {
            if fewest == 0 || stale == PATIENCE {
                break;
            }
            self.sweep(sweep % 2 == 0);
            self.transpose();
            let crossings = self.crossings();
            if crossings < fewest {
                fewest = crossings;
                best.clone_from(&self.layers);
                stale = 0;
            } else {
                stale += 1;
            }
        }
        self.layers = best;
        self.index();
        fewest
    }

    /// Sorts each rank by the mean position of its neighbours in the rank
    /// visited just before it.
    fn sweep(&mut self, downward: bool) {
        let count = self.layers.len();
        for step in 0..count {
            let rank = if downward { step } else { count - 1 - step };
            let neighbours = if downward { &self.up } else { &self.down };
            let mut keyed: Vec<_> = self.layers[rank]
                .iter()
                .map(|&node| {
                    let fixed = &neighbours[node];
                    let barycenter = if fixed.is_empty() {
                        self.position[node] as f64
                    } else {
                        let sum: usize = fixed.iter().map(|&other| self.position[other]).sum();
                        sum as f64 / fixed.len() as f64
                    };
                    (barycenter, node)
                })
                .collect();
            // The sort is stable, so ties keep their current order.
            keyed.sort_by(|a, b| a.0.total_cmp(&b.0));
            for (position, &(_, node)) in keyed.iter().enumerate() {
                self.position[node] = position;
            }
            self.layers[rank] = keyed.into_iter().map(|(_, node)| node).collect();
        }
    }

    /// Swaps neighbouring nodes while doing so removes crossings.
    fn transpose(&mut self) {
        let mut improved = true;
        while improved {
            improved = false;
            for rank in 0..self.layers.len() {
                for index in 1..self.layers[rank].len() {
                    let first = self.layers[rank][index - 1];
                    let second = self.layers[rank][index];
                    if self.pair_crossings(second, first) < self.pair_crossings(first, second) {
                        self.layers[rank].swap(index - 1, index);
                        self.position[first] = index;
                        self.position[second] = index - 1;
                        improved = true;
                    }
                }
            }
        }
    }

    /// Crossings between the edges of two nodes of one rank when `first` is
    /// drawn before `second`.
    fn pair_crossings(&self, first: usize, second: usize) -> usize {
        [&self.up, &self.down]
            .into_iter()
            .map(|neighbours| {
                neighbours[first]
                    .iter()
                    .flat_map(|a| neighbours[second].iter().map(move |b| (a, b)))
                    .filter(|&(&a, &b)| self.position[a] > self.position[b])
                    .count()
            })
            .sum()
    }

    fn crossings(&self) -> usize {
        self.layers
            .iter()
            .map(|layer| {
                let mut edges: Vec<_> = layer
                    .iter()
                    .flat_map(|&node| {
                        self.down[node]
                            .iter()
                            .map(move |&next| (self.position[node], self.position[next]))
                    })
                    .collect();
                edges.sort_unstable();
                inversions(edges.into_iter().map(|(_, next)| next))
            })
            .sum()
    }
}

/// Counts pairs that appear in decreasing order.
fn inversions(values: impl Iterator<Item = usize>) -> usize {
    let mut sorted = Vec::new();
    let mut count = 0;
    for value in values {
        let at = sorted.partition_point(|&seen| seen <= value);
        count += sorted.len() - at;
        sorted.insert(at, value);
    }
    count
}

#[cfg(test)]
mod tests {
    use super::{inversions, place, ranks, Layers};
    use std::collections::BTreeSet;

    fn edges(pairs: &[(usize, usize)]) -> BTreeSet<(usize, usize)> {
        pairs.iter().copied().collect()
    }

    fn crossings(count: usize, pairs: &[(usize, usize)], reduce: bool) -> usize {
        let edges = edges(pairs);
        let mut layers = Layers::new(&ranks(count, &edges), &edges);
        if reduce {
            layers.reduce_crossings();
        }
        layers.crossings()
    }

    #[test]
    fn counts_inversions() {
        assert_eq!(inversions([].into_iter()), 0);
        assert_eq!(inversions([0, 1, 1, 2].into_iter()), 0);
        assert_eq!(inversions([2, 0, 1, 0].into_iter()), 4);
    }

    #[test]
    fn ranks_follow_the_longest_path_to_a_sink() {
        // 0 -> 1 -> 2 and a direct 0 -> 2; 3 is unconnected.
        let ranks = ranks(4, &edges(&[(0, 1), (1, 2), (0, 2)]));
        assert_eq!(ranks, [0, 1, 2, 2]);
    }

    #[test]
    fn cycles_and_self_loops_do_not_prevent_ranking() {
        let placed = place(3, &edges(&[(0, 1), (1, 2), (2, 0), (1, 1)]));
        let ranks: Vec<_> = placed.iter().map(|&(rank, _)| rank).collect();
        assert_eq!(ranks, [0, 1, 2]);
    }

    #[test]
    fn an_empty_graph_has_no_places() {
        assert!(place(0, &BTreeSet::new()).is_empty());
    }

    #[test]
    fn uncrosses_two_edges() {
        // Input order draws 0 above 1 and 2 above 3, crossing 0 -> 3 and 1 -> 2.
        let pairs = [(0, 3), (1, 2)];
        assert_eq!(crossings(4, &pairs, false), 1);
        assert_eq!(crossings(4, &pairs, true), 0);
        let placed = place(4, &edges(&pairs));
        assert_eq!(placed[0].1 < placed[1].1, placed[3].1 < placed[2].1);
    }

    #[test]
    fn positions_are_unique_within_a_rank() {
        let pairs = [
            (0, 2),
            (0, 3),
            (1, 2),
            (1, 4),
            (2, 5),
            (3, 5),
            (4, 5),
            (0, 5),
        ];
        let mut placed = place(6, &edges(&pairs));
        placed.sort_unstable();
        placed.dedup();
        assert_eq!(placed.len(), 6);
    }

    #[test]
    fn reduces_crossings_through_virtual_nodes() {
        // 0 -> 4 spans the rank of 2 and 3, and input order crosses it with 1 -> 2.
        let pairs = [(0, 3), (3, 5), (1, 2), (2, 5), (1, 4), (4, 6), (0, 6)];
        assert!(crossings(7, &pairs, true) <= crossings(7, &pairs, false));
        let placed = place(7, &edges(&pairs));
        assert_eq!(placed.len(), 7);
    }

    #[test]
    fn never_returns_more_crossings_than_the_input_order() {
        // A dense bipartite-like graph that cannot be drawn without crossings.
        let mut pairs = Vec::new();
        for source in 0..5 {
            for destination in 5..10 {
                if (source * 7 + destination * 3) % 4 != 0 {
                    pairs.push((source, destination));
                }
            }
        }
        let before = crossings(10, &pairs, false);
        let after = crossings(10, &pairs, true);
        assert!(after > 0);
        assert!(after <= before);
    }
}
