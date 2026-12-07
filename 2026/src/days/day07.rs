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

impl Instruction {
    fn equation(&self) -> (Vec<(&str, i128)>, Point) {
        match self {
            Instruction::Exact { id, x, y } => (vec![(id.as_str(), 1)], Point { x: *x, y: *y }),
            Instruction::Relative { id, id2, x, y } => (
                vec![(id.as_str(), 1), (id2.as_str(), -1)],
                Point { x: *x, y: *y },
            ),
            Instruction::Between { id, id2, id3 } => (
                vec![(id.as_str(), 2), (id2.as_str(), -1), (id3.as_str(), -1)],
                Point { x: 0, y: 0 },
            ),
        }
    }
}

fn parse_instructions(instructions: &[Instruction]) -> (Positions, Vec<&Instruction>) {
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

    (positions, remaining)
}

fn gcd(a: i128, b: i128) -> i128 {
    if b == 0 { a.abs() } else { gcd(b, a % b) }
}

fn solve_linear(remaining: &[&Instruction], positions: &Positions, target: &str) -> Option<Point> {
    let mut columns: FxHashMap<&str, usize> = FxHashMap::default();
    for (terms, _) in remaining.iter().map(|i| i.equation()) {
        for (id, _) in terms {
            if !positions.contains_key(id) {
                let next = columns.len();
                columns.entry(id).or_insert(next);
            }
        }
    }
    let n_unknowns = columns.len();
    let (rhs_x, rhs_y) = (n_unknowns, n_unknowns + 1);

    let mut rows: Vec<Vec<i128>> = remaining
        .iter()
        .map(|i| {
            let (terms, rhs) = i.equation();
            let mut row = vec![0; n_unknowns + 2];
            row[rhs_x] = rhs.x.into();
            row[rhs_y] = rhs.y.into();
            for (id, coef) in terms {
                if let Some(&col) = columns.get(id) {
                    row[col] += coef;
                } else {
                    let known = positions[id];
                    row[rhs_x] -= coef * i128::from(known.x);
                    row[rhs_y] -= coef * i128::from(known.y);
                }
            }
            row
        })
        .collect();

    // Gauss–Jordan elimination
    let mut rank = 0;
    for col in 0..n_unknowns {
        let Some(found) = (rank..rows.len()).find(|&i| rows[i][col] != 0) else {
            // free unknown
            continue;
        };
        rows.swap(found, rank);
        let pivot = rows[rank].clone();
        for (i, row) in rows.iter_mut().enumerate() {
            let factor = row[col];
            if i == rank || factor == 0 {
                continue;
            }
            for (v, &pv) in row.iter_mut().zip(&pivot) {
                *v = *v * pivot[col] - pv * factor;
            }
            let divisor = row.iter().fold(0, |acc, &v| gcd(acc, v));
            if divisor > 1 {
                for v in row.iter_mut() {
                    *v /= divisor;
                }
            }
        }
        rank += 1;
    }

    let t = *columns.get(target)?;
    let row = rows
        .iter()
        .find(|row| row[t] != 0 && (0..n_unknowns).all(|j| j == t || row[j] == 0))?;
    let solve = |rhs: i128| {
        (rhs % row[t] == 0)
            .then(|| i32::try_from(rhs / row[t]).ok())
            .flatten()
    };
    Some(Point {
        x: solve(row[rhs_x])?,
        y: solve(row[rhs_y])?,
    })
}

pub fn part_1(input: &str) -> Result<String> {
    let instructions = parse(input);
    let (positions, _) = parse_instructions(&instructions);
    let shovel = positions.get("SHOVEL").context("I didn't find it!")?;
    Ok(format!("{},{}", shovel.x, shovel.y))
}

pub fn part_2(input: &str) -> Result<String> {
    let instructions = parse(input);
    let (positions, remaining) = parse_instructions(&instructions);
    let x = solve_linear(&remaining, &positions, "X").context("X is not determined")?;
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
