use std::cmp::Reverse;
use std::collections::{BinaryHeap, VecDeque};

use anyhow::Result;
use fxhash::{FxHashMap, FxHashSet};

type Point = (i32, i32);
type Points = FxHashSet<Point>;

const NEIGHBOURS: [Point; 4] = [(0, -1), (0, 1), (-1, 0), (1, 0)];

#[derive(Debug, Default)]
struct Region {
    robots: Points,
    paths: Points,
    shelters: Points,
}

fn parse_region(input: &str) -> Region {
    let mut region = Region::default();

    for (i, line) in input.lines().enumerate() {
        for (j, ch) in line.bytes().enumerate() {
            let p = (i as i32, j as i32);
            match ch {
                b'#' => continue,
                b'S' => _ = region.shelters.insert(p),
                b'@' => _ = region.robots.insert(p),
                b'.' => {}
                _ => unreachable!("Unexpected character {:?}", ch as char),
            }
            region.paths.insert(p);
        }
    }

    region
}

fn parse(input: &str) -> Vec<Region> {
    input.split("\n\n").map(parse_region).collect()
}

fn find_shelter(start: Point, paths: &Points, shelters: &Points) -> usize {
    let mut seen = Points::from_iter([start]);
    let mut queue = VecDeque::from([(start, 0)]);

    while let Some((current, n)) = queue.pop_front() {
        if shelters.contains(&current) {
            return n;
        }
        queue.extend(
            NEIGHBOURS
                .into_iter()
                .map(|(di, dj)| (current.0 + di, current.1 + dj))
                .filter(|p| paths.contains(p) && seen.insert(*p))
                .map(|p| (p, n + 1)),
        );
    }

    unreachable!("No shelter reachable from {start:?}!")
}

fn count_instructions(region: &Region) -> usize {
    region
        .robots
        .iter()
        .map(|&start| find_shelter(start, &region.paths, &region.shelters))
        .sum()
}

pub fn part_1(input: &str) -> Result<usize> {
    let result = parse(input).iter().map(count_instructions).product();
    Ok(result)
}

fn shelter_distances(r: &Region) -> FxHashMap<Point, usize> {
    let mut dist: FxHashMap<Point, usize> = r.shelters.iter().map(|&s| (s, 0)).collect();
    let mut queue: VecDeque<Point> = r.shelters.iter().copied().collect();
    while let Some(p) = queue.pop_front() {
        let d = dist[&p];
        for (di, dj) in NEIGHBOURS {
            let q = (p.0 + di, p.1 + dj);
            if r.paths.contains(&q) && !dist.contains_key(&q) {
                dist.insert(q, d + 1);
                queue.push_back(q);
            }
        }
    }
    dist
}

fn find_shelter_parallel(r: &Region) -> usize {
    let dist = shelter_distances(r);
    let min_remaining = |state: &[Point]| state.iter().map(|p| dist[p]).max().unwrap_or(0);

    let start: Vec<Point> = r.robots.iter().copied().collect();
    let mut seen = FxHashSet::default();
    let mut queue = BinaryHeap::from([Reverse((min_remaining(&start), 0, start))]);

    while let Some(Reverse((_, n, current))) = queue.pop() {
        if current.iter().all(|c| r.shelters.contains(c)) {
            return n;
        }
        if !seen.insert(current.clone()) {
            continue;
        }

        for (di, dj) in NEIGHBOURS {
            let next: Vec<Point> = current
                .iter()
                .map(|&(i, j)| {
                    let p = (i + di, j + dj);
                    if r.paths.contains(&p) { p } else { (i, j) }
                })
                .collect();

            if !seen.contains(&next) {
                queue.push(Reverse((n + 1 + min_remaining(&next), n + 1, next)));
            }
        }
    }

    unreachable!("No solution found")
}

pub fn part_2(input: &str) -> Result<usize> {
    let result: usize = parse(input).iter().map(find_shelter_parallel).product();
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EX).unwrap(), 48384);
    }

    #[test]
    fn test_part_2() {
        assert_eq!(part_2(EX).unwrap(), 11424);
    }
}
