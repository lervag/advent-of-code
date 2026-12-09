use std::collections::VecDeque;

use anyhow::Result;
use fxhash::FxHashMap;
use itertools::iproduct;

type Point = (i32, i32);
type TileMap = FxHashMap<Point, u8>;

const TV: u8 = 1;
const TH: u8 = 2;
const TF: u8 = 4;
const T7: u8 = 8;
const TL: u8 = 16;
const TJ: u8 = 32;
const DAMAGED: u8 = TV | TH | TF | T7 | TL | TJ;

const OB: u8 = 64;

const CONNECTS_UP: u8 = TV | TL | TJ;
const CONNECTS_DOWN: u8 = TV | TF | T7;
const CONNECTS_LEFT: u8 = TH | T7 | TJ;
const CONNECTS_RIGHT: u8 = TH | TF | TL;

const NEIGHBOURS: [Point; 4] = [(0, -1), (0, 1), (-1, 0), (1, 0)];

fn parse(input: &str) -> TileMap {
    input
        .lines()
        .enumerate()
        .flat_map(|(i, line)| {
            line.chars().enumerate().map(move |(j, ch)| {
                let value = match ch {
                    '|' => TV,
                    '-' => TH,
                    'F' => TF,
                    '7' => T7,
                    'L' => TL,
                    'J' => TJ,
                    '.' => DAMAGED,
                    '#' => OB,
                    _ => unreachable!("Unexpected character {ch:?}"),
                };
                ((i as i32, j as i32), value)
            })
        })
        .collect()
}

#[expect(dead_code, reason = "debug helper")]
fn tile_to_char(tile: u8) -> char {
    match tile {
        TV => '|',
        TH => '-',
        TF => 'F',
        T7 => '7',
        TL => 'L',
        TJ => 'J',
        OB => '#',
        _ => '.',
    }
}

#[expect(dead_code, reason = "debug helper")]
fn print_tilemap(map: &TileMap) {
    let nx = map.keys().map(|p| p.1).max().unwrap();
    let ny = map.keys().map(|p| p.0).max().unwrap();

    for i in 0..=ny {
        for j in 0..=nx {
            let tile = map.get(&(i, j)).copied().unwrap_or(OB);
            print!("{}", tile_to_char(tile));
        }
        println!();
    }
}

fn print_time_for_tile(tile: u8, position: Point) -> usize {
    let print_time = match tile {
        TV => 2,
        TH => 3,
        TF => 5,
        T7 => 7,
        TL => 11,
        TJ => 13,
        _ => 0,
    };
    let position_factor = (1 + position.0 + 1000 * position.1) as usize;
    position_factor * print_time
}

fn print_time_for_map(map: &TileMap) -> usize {
    map.iter()
        .map(|(&position, &tile)| print_time_for_tile(tile, position))
        .sum()
}

fn intersects(a: u8, b: u8) -> bool {
    a & b != 0
}

fn is_subset(a: u8, b: u8) -> bool {
    a & !b == 0
}

fn constrain_by_neighbour(candidates: &mut u8, neighbour: u8, toward_me: u8, toward_it: u8) {
    if !intersects(neighbour, toward_me) {
        // Neighbour can't connect to me, so remove connections
        *candidates &= !toward_it;
    } else if is_subset(neighbour, toward_me) {
        // Neighbour must connect to me, so I must point at it
        *candidates &= toward_it;
    }
}

fn is_trace_or_obstruction(tile: u8) -> bool {
    tile.is_power_of_two()
}

fn tile_at(map: &TileMap, position: Point) -> u8 {
    map.get(&position).copied().unwrap_or(OB)
}

fn deduce_tile(tile: u8, left: u8, right: u8, above: u8, below: u8) -> u8 {
    let mut candidates = tile;
    constrain_by_neighbour(&mut candidates, above, CONNECTS_DOWN, CONNECTS_UP);
    constrain_by_neighbour(&mut candidates, below, CONNECTS_UP, CONNECTS_DOWN);
    constrain_by_neighbour(&mut candidates, left, CONNECTS_RIGHT, CONNECTS_LEFT);
    constrain_by_neighbour(&mut candidates, right, CONNECTS_LEFT, CONNECTS_RIGHT);
    candidates
}

fn deduce_map(tilemap: &mut TileMap) {
    let nx = tilemap.keys().map(|p| p.1).max().unwrap();
    let ny = tilemap.keys().map(|p| p.0).max().unwrap();

    let mut queue: VecDeque<Point> = iproduct!(0..=ny, 0..=nx)
        .filter(|p| !is_trace_or_obstruction(tilemap[p]))
        .collect();

    while let Some((i, j)) = queue.pop_front() {
        let tile = tile_at(tilemap, (i, j));
        let left = tile_at(tilemap, (i, j - 1));
        let right = tile_at(tilemap, (i, j + 1));
        let above = tile_at(tilemap, (i - 1, j));
        let below = tile_at(tilemap, (i + 1, j));
        let new_tile = deduce_tile(tile, left, right, above, below);

        if new_tile != tile {
            tilemap.insert((i, j), new_tile);
            for (di, dj) in NEIGHBOURS {
                let p = (i + di, j + dj);
                if let Some(&tile) = tilemap.get(&p)
                    && !is_trace_or_obstruction(tile)
                {
                    queue.push_front(p);
                }
            }
        }
    }
}

pub fn part_1(input: &str) -> Result<usize> {
    let mut tilemap = parse(input);
    deduce_map(&mut tilemap);
    Ok(print_time_for_map(&tilemap))
}

pub fn part_2(_input: &str) -> Result<usize> {
    anyhow::bail!("not implemented yet")
}

#[cfg(test)]
mod tests {
    use super::*;

    const BOARD1_INPUT: &str = "\
F-7
|#|
L-J
";

    const BOARD2_INPUT: &str = "\
F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J
";

    const EXAMPLE: &str = "\
...#..
......
F...F.
L..7..
......
...#..
";

    #[test]
    fn test_print_times() {
        let board1 = parse(BOARD1_INPUT);
        let board2 = parse(BOARD2_INPUT);
        assert_eq!(print_time_for_map(&board1), 50104);
        assert_eq!(print_time_for_map(&board2), 1_853_455);
    }

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EXAMPLE).unwrap(), 290_521);
    }

    #[test]
    #[ignore = "part 2 is not solved yet"]
    fn test_part_2() {
        assert_eq!(part_2(EXAMPLE).unwrap(), 662_985);
        assert_eq!(part_2(BOARD2_INPUT).unwrap(), 2_663_193);
    }
}
