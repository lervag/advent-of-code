use std::ops::{Add, Mul, Sub};

use anyhow::{Context, Result};
use fxhash::FxHashMap;
use sscanf::{FromScanf, sscanf};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Point {
    x: i32,
    y: i32,
}

impl Add for Point {
    type Output = Point;
    fn add(self, rhs: Point) -> Point {
        Point {
            x: self.x + rhs.x,
            y: self.y + rhs.y,
        }
    }
}

impl Sub for Point {
    type Output = Point;
    fn sub(self, rhs: Point) -> Point {
        Point {
            x: self.x - rhs.x,
            y: self.y - rhs.y,
        }
    }
}

impl Mul<i32> for Point {
    type Output = Point;
    fn mul(self, k: i32) -> Point {
        Point {
            x: self.x * k,
            y: self.y * k,
        }
    }
}

impl Point {
    fn midpoint(self, other: Point) -> Point {
        Point {
            x: self.x.midpoint(other.x),
            y: self.y.midpoint(other.y),
        }
    }
}

type Positions = FxHashMap<String, Point>;

#[derive(FromScanf, Debug)]
enum Instruction {
    #[sscanf(format = "{id} is at {x},{y}")]
    Exact { id: String, x: i32, y: i32 },

    #[sscanf(format = "{id} is {x},{y} from {id2}")]
    Relative {
        id: String,
        id2: String,
        x: i32,
        y: i32,
    },

    #[sscanf(format = "{id} is between {id2} and {id3}")]
    Between {
        id: String,
        id2: String,
        id3: String,
    },
}

fn parse(input: &str) -> Vec<Instruction> {
    input
        .lines()
        .map(|s| sscanf!(s, "{Instruction}").unwrap())
        .collect()
}

fn parse_instructions(instructions: &[Instruction]) -> Positions {
    let mut remaining: Vec<&Instruction> = instructions.iter().collect();
    let mut positions = Positions::default();
    let mut n = 0;

    while !(remaining.is_empty() || n == remaining.len()) {
        n = remaining.len();
        remaining.retain(|&i| {
            let get = |k: &String| positions.get(k).copied();
            let (key, p) = match i {
                Instruction::Exact { id, x, y } => (id, Point { x: *x, y: *y }),
                Instruction::Relative { id, id2, x, y } => {
                    let d = Point { x: *x, y: *y };
                    match (get(id), get(id2)) {
                        (None, Some(b)) => (id, b + d),
                        (Some(a), None) => (id2, a - d),
                        (Some(_), Some(_)) => return false,
                        (None, None) => return true,
                    }
                }
                Instruction::Between { id, id2, id3 } => match (get(id), get(id2), get(id3)) {
                    (None, Some(b), Some(c)) => (id, b.midpoint(c)),
                    (Some(a), None, Some(c)) => (id2, a * 2 - c),
                    (Some(a), Some(b), None) => (id3, a * 2 - b),
                    (Some(_), Some(_), Some(_)) => return false,
                    _ => return true,
                },
            };
            positions.insert(key.clone(), p);
            false
        });
    }

    positions
}

pub fn part_1(input: &str) -> Result<String> {
    let instructions = parse(input);
    let positions = parse_instructions(&instructions);
    let shovel = positions.get("SHOVEL").context("I didn't find it!")?;
    Ok(format!("{},{}", shovel.x, shovel.y))
}

pub fn part_2(input: &str) -> Result<String> {
    let instructions = parse(input);
    let positions = parse_instructions(&instructions);
    let x = positions.get("X").context("I didn't find it!")?;
    Ok(format!("{},{}", x.x, x.y))
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EX).unwrap(), "10185,13797");
    }
}
