use std::collections::HashMap;

use anyhow::{Result, anyhow};
use itertools::Itertools;

const WAYPOINTS: &str = "roygbv";
const N: usize = WAYPOINTS.len();

fn distance(from: usize, to: usize) -> usize {
    (to + N - from - 1) % N + 1
}

fn find_next_waypoint(position: usize, instruction: char) -> Result<usize> {
    WAYPOINTS
        .find(instruction)
        .map(|target| position + distance(position % N, target))
        .ok_or_else(|| anyhow!("Bad instruction {instruction}"))
}

fn get_next_waypoint(index: usize, freqs: &HashMap<char, usize>) -> Option<(usize, char)> {
    let (left, right) = WAYPOINTS.split_at(index + 1);
    let sorted_waypoints: String = left.chars().rev().chain(right.chars().rev()).collect();

    sorted_waypoints
        .chars()
        .enumerate()
        .find(|(_, c)| freqs.contains_key(c))
        .map(|(n, c)| (N - n, c))
}

pub fn part_1(input: &str) -> Result<usize> {
    input.trim().chars().try_fold(0, find_next_waypoint)
}

pub fn part_2(input: &str) -> Result<usize> {
    let mut freqs = input.trim().chars().counts();
    let mut total = 0;
    let mut index = 0;
    while let Some((d, instruction)) = get_next_waypoint(index, &freqs) {
        let count = freqs.remove(&instruction).unwrap();
        total += d + N * (count - 1);
        index = (index + d) % N;
    }

    Ok(total)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_part_1() {
        for (input, value) in &[
            ("obbvb\n", 16),
            ("roygbv", 11),
            ("vbgyor", 30),
            ("vvvvvv", 35),
        ] {
            assert_eq!(part_1(input).unwrap(), *value);
        }
    }

    #[test]
    fn test_part_2() {
        for (input, value) in &[
            ("rybryb\n", 32),
            ("vrvbvg", 33),
            ("groovyyoyo", 55),
            ("roygbvroygbvroygbv", 103),
        ] {
            assert_eq!(part_2(input).unwrap(), *value);
        }
    }
}
