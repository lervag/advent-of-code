use anyhow::Result;
use fxhash::FxHashMap;
use sscanf::{FromScanf, sscanf};

#[derive(FromScanf, Debug)]
enum Instruction {
    #[sscanf(format = "acc = acc + {b}")]
    Add { b: i64 },

    #[sscanf(format = "acc = acc + {b} if acc < {c}")]
    AddIfLess { b: i64, c: i64 },

    #[sscanf(format = "acc = acc + {b} if acc > {c}")]
    AddIfGreater { b: i64, c: i64 },

    #[sscanf(format = "acc = {b} - acc")]
    Subtract { b: i64 },

    #[sscanf(format = "acc = {b} - acc if acc < {c}")]
    SubtractIfLess { b: i64, c: i64 },

    #[sscanf(format = "acc = {b} - acc if acc > {c}")]
    SubtractIfGreater { b: i64, c: i64 },
}

fn parse(input: &str) -> Vec<Instruction> {
    input
        .lines()
        .map(|s| sscanf!(s, "{Instruction}").unwrap())
        .collect()
}

fn run_logistics(instructions: &[Instruction], target: i64) -> i64 {
    instructions.iter().fold(target, |acc, expr| match *expr {
        Instruction::Add { b } => acc + b,
        Instruction::AddIfLess { b, c } if acc < c => acc + b,
        Instruction::AddIfGreater { b, c } if acc > c => acc + b,
        Instruction::Subtract { b } => b - acc,
        Instruction::SubtractIfLess { b, c } if acc < c => b - acc,
        Instruction::SubtractIfGreater { b, c } if acc > c => b - acc,
        _ => acc,
    })
}

pub fn part_1(input: &str) -> Result<i64> {
    let instructions = parse(input);
    let location = run_logistics(&instructions, 2026);
    Ok(location)
}

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
struct Range {
    low: i64,
    high: i64,
}

impl Range {
    const ALL: Self = Self {
        low: i64::MIN / 2,
        high: i64::MAX / 2,
    };

    fn contains(self, b: i64) -> bool {
        self.low <= b && b <= self.high
    }

    fn shift(self, b: i64) -> Self {
        Self {
            low: self.low + b,
            high: self.high + b,
        }
    }

    fn reflect(self, b: i64) -> Self {
        Self {
            low: b - self.high,
            high: b - self.low,
        }
    }

    fn split_at(self, c: i64) -> (Option<Self>, Option<Self>) {
        if self.high < c {
            (Some(self), None)
        } else if self.low >= c {
            (None, Some(self))
        } else {
            (
                Some(Self {
                    high: c - 1,
                    ..self
                }),
                Some(Self { low: c, ..self }),
            )
        }
    }
}

fn run_instruction_on_range(
    range: Range,
    instruction: &Instruction,
) -> impl Iterator<Item = Range> {
    match *instruction {
        Instruction::Add { b } => [Some(range.shift(b)), None],
        Instruction::Subtract { b } => [Some(range.reflect(b)), None],
        Instruction::AddIfLess { b, c } => {
            let (lt, ge) = range.split_at(c);
            [lt.map(|r| r.shift(b)), ge]
        }
        Instruction::SubtractIfLess { b, c } => {
            let (lt, ge) = range.split_at(c);
            [lt.map(|r| r.reflect(b)), ge]
        }
        Instruction::AddIfGreater { b, c } => {
            let (le, gt) = range.split_at(c + 1);
            [le, gt.map(|r| r.shift(b))]
        }
        Instruction::SubtractIfGreater { b, c } => {
            let (le, gt) = range.split_at(c + 1);
            [le, gt.map(|r| r.reflect(b))]
        }
    }
    .into_iter()
    .flatten()
}

type RangeMap = FxHashMap<Range, usize>;

fn restrict_ranges(ranges: RangeMap, instruction: &Instruction) -> RangeMap {
    let mut next_map = RangeMap::default();

    for (range, count) in ranges {
        for new_range in run_instruction_on_range(range, instruction) {
            *next_map.entry(new_range).or_default() += count;
        }
    }

    next_map
}

pub fn part_2(input: &str) -> Result<usize> {
    let count_locations = parse(input)
        .iter()
        .fold([(Range::ALL, 1)].into_iter().collect(), restrict_ranges)
        .into_iter()
        .filter_map(|(r, n)| r.contains(2026).then_some(n))
        .sum();

    Ok(count_locations)
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EX).unwrap(), 3545);
    }

    #[test]
    fn test_part_2() {
        assert_eq!(part_2(EX).unwrap(), 40);
    }
}
