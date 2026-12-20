#![allow(dead_code, reason = "TODO: remove once part 1 uses the parsed rooms")]

use anyhow::Result;
use fxhash::FxHashMap;
use std::collections::VecDeque;

type Point = (usize, usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Edge {
    Left,
    Top,
    Right,
    Bottom,
}

impl Edge {
    const ALL: [Self; 4] = [Self::Left, Self::Top, Self::Right, Self::Bottom];
}

#[derive(Clone, Debug, PartialEq, Eq, Default)]
struct Grid<T> {
    cells: Vec<T>,
    size: usize,
}

impl<T: Copy> Grid<T> {
    fn get(&self, row: usize, col: usize) -> T {
        self.cells[row * self.size + col]
    }
}

impl Grid<bool> {
    fn opening(&self, edge: Edge) -> Point {
        let last = self.size - 1;
        (0..self.size)
            .map(|i| match edge {
                Edge::Left => (i, 0),
                Edge::Top => (0, i),
                Edge::Right => (i, last),
                Edge::Bottom => (last, i),
            })
            .find(|&(r, c)| self.get(r, c))
            .expect("every edge has an opening")
    }

    fn find_shortest_distances(&self, start: Point) -> Vec<Option<usize>> {
        let n = self.size;
        let mut dist = vec![None; self.cells.len()];
        dist[start.0 * n + start.1] = Some(0);
        let mut queue = VecDeque::from([(start, 0)]);
        while let Some(((r, c), d)) = queue.pop_front() {
            let neighbours = [
                r.checked_sub(1).map(|r| (r, c)),
                (r + 1 < n).then_some((r + 1, c)),
                c.checked_sub(1).map(|c| (r, c)),
                (c + 1 < n).then_some((r, c + 1)),
            ];
            for (nr, nc) in neighbours.into_iter().flatten() {
                let i = nr * n + nc;
                if self.cells[i] && dist[i].is_none() {
                    dist[i] = Some(d + 1);
                    queue.push_back(((nr, nc), d + 1));
                }
            }
        }
        dist
    }
}

type Recursive = Grid<char>;

type Distances = [[Option<usize>; 4]; 4];

#[derive(Debug, Default)]
struct Mundane {
    dist: Distances,
}

impl Mundane {
    fn dist(&self, from: Edge, to: Edge) -> Option<usize> {
        self.dist[from as usize][to as usize]
    }
}

#[derive(Debug, Default)]
struct Room {
    recursive: Recursive,
    mundane: Mundane,
}

fn parse_recursive(input: &str, size: usize) -> Recursive {
    let cells = input.lines().flat_map(str::chars).collect();
    Recursive { cells, size }
}

fn parse_mundane(input: &str, size: usize) -> Mundane {
    let cells = input
        .lines()
        .flat_map(str::bytes)
        .map(|b| b == b'.')
        .collect();
    let grid = Grid { cells, size };

    let openings = Edge::ALL.map(|e| grid.opening(e));
    let mut dist = [[None; 4]; 4];
    for (from, &start) in openings.iter().enumerate() {
        let reached = grid.find_shortest_distances(start);
        for (to, &(r, c)) in openings.iter().enumerate() {
            dist[from][to] = reached[r * size + c];
        }
    }
    Mundane { dist }
}

fn parse_room(input: &str) -> (char, Room) {
    let (name, rooms) = input.split_once("\n\n").unwrap();
    let (recursive_str, mundane_str) = rooms.split_once("\n\n").unwrap();
    let size = recursive_str.lines().next().map_or(0, str::len);
    (
        name.as_bytes()[6] as char,
        Room {
            recursive: parse_recursive(recursive_str, size),
            mundane: parse_mundane(mundane_str, size),
        },
    )
}

fn parse(input: &str) -> FxHashMap<char, Room> {
    input.split("\n\n\n").map(parse_room).collect()
}

fn deploy(room: char, rooms: &FxHashMap<char, Room>, depth: usize) -> usize {
    0
}

pub fn part_1(input: &str) -> Result<usize> {
    let rooms = parse(input);
    let n = deploy('T', &rooms, 9);
    Ok(n)
}

pub fn part_2(_input: &str) -> Result<usize> {
    anyhow::bail!("not implemented yet")
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
Room \"T\":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room \"t\":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room \"9\":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room \"2\":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##
";

    #[test]
    fn test_mundane_distances() {
        use Edge::{Bottom, Left, Right, Top};
        let rooms = parse(EX);

        let t = &rooms[&'T'].mundane;
        assert_eq!(t.dist(Left, Right), Some(6));
        assert_eq!(t.dist(Left, Top), Some(8));
        assert_eq!(t.dist(Left, Bottom), Some(4));
        assert_eq!(t.dist(Top, Right), Some(4));
        assert_eq!(t.dist(Top, Bottom), Some(6));
        assert_eq!(t.dist(Right, Bottom), Some(4));
        assert_eq!(t.dist(Right, Left), t.dist(Left, Right));

        // Room 9 is walled off: every opening only reaches itself
        let nine = &rooms[&'9'].mundane;
        for a in Edge::ALL {
            for b in Edge::ALL {
                let expected = (a == b).then_some(0);
                assert_eq!(nine.dist(a, b), expected, "{a:?} -> {b:?}");
            }
        }
    }

    #[test]
    fn test_part_1() {
        let rooms = parse(EX);
        assert_eq!(deploy('T', &rooms, 1), 40);
        assert_eq!(deploy('T', &rooms, 9), 19_472_200);
    }

    #[test]
    #[ignore = "part 2 is not solved yet"]
    fn test_part_2() {
        assert_eq!(part_2(EX).unwrap(), 0);
    }
}
