use anyhow::Result;
use fxhash::{FxHashMap, FxHashSet};

type Connections = FxHashMap<usize, FxHashSet<usize>>;
type Point = (i16, i16);
type Grid = FxHashMap<Point, usize>;
type Positions = FxHashMap<usize, Point>;

fn parse(input: &str) -> Connections {
    input.lines().fold(FxHashMap::default(), |mut acc, line| {
        let (source_str, connected_strs) = line.split_once('-').unwrap();
        let source: usize = source_str.parse().unwrap();

        for target_str in connected_strs.split(',') {
            let target: usize = target_str.parse().unwrap();
            acc.entry(target).or_default().insert(source);
            acc.entry(source).or_default().insert(target);
        }

        acc
    })
}

fn connections_to_grid(connections: &Connections) -> Grid {
    let (&corner, _) = connections
        .iter()
        .find(|(_, neighbours)| neighbours.len() == 2)
        .unwrap();

    let (mut grid, mut positions) = fill_grid_by_edges(
        corner,
        (0, 0),
        FxHashMap::default(),
        FxHashMap::default(),
        connections,
    );

    let mut k = 1;
    while positions.len() < connections.len() {
        let corner = connections[&grid[&(k - 1, k)]]
            .iter()
            .copied()
            .find(|n| !positions.contains_key(n))
            .unwrap();
        (grid, positions) = fill_grid_by_edges(corner, (k, k), grid, positions, connections);
        k += 1;
    }

    grid
}

fn fill_grid_by_edges(
    corner_value: usize,
    corner_pos: Point,
    mut grid: Grid,
    mut positions: Positions,
    connections: &Connections,
) -> (Grid, Positions) {
    let edges: Connections = connections
        .iter()
        .filter(|(id, _)| !positions.contains_key(*id))
        .map(|(&id, neighbours)| {
            let neighbours: FxHashSet<usize> = neighbours
                .iter()
                .copied()
                .filter(|nid| !positions.contains_key(nid))
                .collect();
            (id, neighbours)
        })
        .filter(|(_, neighbours)| neighbours.len() < 4)
        .collect();

    grid.insert(corner_pos, corner_value);
    positions.insert(corner_value, corner_pos);

    let above_right = grid.get(&(corner_pos.0 - 1, corner_pos.1 + 1));
    let Some(mut current) = edges[&corner_value]
        .iter()
        .copied()
        .find(|n| above_right.is_none_or(|ar| connections[n].contains(ar)))
    else {
        return (grid, positions);
    };

    let mut pos = corner_pos;
    let mut dir: Point = (0, 1);
    loop {
        pos = (pos.0 + dir.0, pos.1 + dir.1);
        grid.insert(pos, current);
        positions.insert(current, pos);

        if edges[&current].len() == 2 {
            dir = (dir.1, -dir.0);
        }

        let Some(next) = edges[&current]
            .iter()
            .copied()
            .find(|n| edges.contains_key(n) && !positions.contains_key(n))
        else {
            break;
        };
        current = next;
    }

    (grid, positions)
}

pub fn part_1(input: &str) -> Result<usize> {
    let connections = parse(input);
    let grid = connections_to_grid(&connections);
    let xmax = grid.keys().map(|&(_, x)| x).max().unwrap();
    let ymax = grid.keys().map(|&(y, _)| y).max().unwrap();

    Ok(grid[&(ymax / 2, xmax / 2)])
}

pub fn part_2(_input: &str) -> Result<usize> {
    // let connections = parse(input);
    // println!("{connections:?}");
    anyhow::bail!("not implemented yet")
}

#[cfg(test)]
mod tests {
    use super::*;

    const INSTRUCTION_MANUAL: &str = "\
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(INSTRUCTION_MANUAL).unwrap(), 6);
    }

    #[test]
    #[ignore = "part 2 is not solved yet"]
    fn test_part_2() {
        assert_eq!(part_2(INSTRUCTION_MANUAL).unwrap(), 0);
    }
}
