use std::collections::HashSet;

use anyhow::Result;
use itertools::iproduct;
use rayon::iter::{IntoParallelIterator, ParallelIterator};

type Point = (usize, usize);

fn get_tree_positions(input: &str) -> (usize, HashSet<Point>) {
    let forest_size = input.lines().count();
    let tree_positions = input
        .lines()
        .enumerate()
        .flat_map(|(i, line)| {
            line.chars()
                .enumerate()
                .filter_map(move |(j, c)| (c == '#').then_some((i, j)))
        })
        .collect();

    (forest_size, tree_positions)
}

fn count_squares(size: usize, trees: &HashSet<Point>) -> usize {
    let tree_map: Vec<Vec<bool>> = (0..size)
        .map(|i| (0..size).map(|j| trees.contains(&(i, j))).collect())
        .collect();

    let is_tree = |(i, j): Point| -> bool { tree_map[i][j] };

    trees
        .iter()
        .map(|&(i, j)| {
            (1..(size - i).min(size - j))
                .filter(|&side| {
                    is_tree((i, j + side))
                        && is_tree((i + side, j))
                        && is_tree((i + side, j + side))
                })
                .count()
        })
        .sum()
}

fn count_more_squares(size: usize, trees: &HashSet<Point>) -> usize {
    let tree_map: Vec<Vec<bool>> = (0..size)
        .map(|i| (0..size).map(|j| trees.contains(&(i, j))).collect())
        .collect();

    let is_tree = |(i, j): Point| -> bool { tree_map[i][j] };

    let n = size.cast_signed();
    let to_grid = |(r, c): (isize, isize)| -> Option<Point> {
        let r = usize::try_from(r).ok()?;
        let c = usize::try_from(c).ok()?;
        (r < size && c < size).then_some((r, c))
    };

    trees
        .into_par_iter()
        .map(|&(i, j)| {
            let (i, j) = (i.cast_signed(), j.cast_signed());

            iproduct!(1..n, 0..n)
                .filter_map(|(dy, dx)| {
                    Some((
                        to_grid((i + dy, j + dx))?,
                        to_grid((i - dx, j + dy))?,
                        to_grid((i + dy - dx, j + dx + dy))?,
                    ))
                })
                .filter(|&(a, b, c)| is_tree(a) && is_tree(b) && is_tree(c))
                .count()
        })
        .sum()
}

pub fn part_1(input: &str) -> Result<usize> {
    let (n, trees) = get_tree_positions(input);
    Ok(count_squares(n, &trees))
}

pub fn part_2(input: &str) -> Result<usize> {
    let (n, trees) = get_tree_positions(input);
    Ok(count_more_squares(n, &trees))
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLES: &[(&str, usize)] = &[
        (
            "\
#.###
.##.#
##.##
.#.#.
.##.#
",
            1,
        ),
        (
            "\
#...#
.....
..#.#
.....
#.#.#
",
            2,
        ),
        (
            "\
.##..
.##.#
.....
#.##.
..##.
",
            2,
        ),
        (
            "\
#.#.#
.....
#.#.#
.....
#.#.#
",
            5,
        ),
        (
            "\
#####
#####
#####
#####
#####
",
            30,
        ),
    ];

    #[test]
    fn test_part_1() {
        for (input, value) in EXAMPLES {
            assert_eq!(part_1(input).unwrap(), *value);
        }
    }

    const EXAMPLES2: &[(&str, usize)] = &[
        (
            "\
#...#
.....
.....
.....
#...#
",
            1,
        ),
        (
            "\
.#...
....#
.....
#....
...#.
",
            1,
        ),
        (
            "\
....#..
.......
#......
.......
......#
.......
..#....
",
            1,
        ),
        (
            "\
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
",
            6,
        ),
        (
            "\
#.###
.##.#
##.##
.#.#.
.##.#
",
            5,
        ),
        (
            "\
#######
#######
#######
#######
#######
#######
#######
",
            196,
        ),
    ];

    #[test]
    fn test_part_2() {
        for (input, value) in EXAMPLES2 {
            assert_eq!(part_2(input).unwrap(), *value);
        }
    }
}
