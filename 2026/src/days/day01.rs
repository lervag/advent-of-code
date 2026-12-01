use anyhow::Result;
use itertools::Itertools;

fn sorted_by_frequency(input: &str) -> Vec<(usize, usize)> {
    input
        .lines()
        .map(|line| line.parse::<usize>().unwrap())
        .counts()
        .into_iter()
        .sorted_by_key(|(_, count)| *count)
        .collect()
}

pub fn part_1(input: &str) -> Result<usize> {
    let sorted = sorted_by_frequency(input);
    let largest_buckets = sorted[sorted.len() - 3..].iter();
    Ok(largest_buckets.map(|(num, _)| num).product())
}

pub fn part_2(input: &str) -> Result<usize> {
    let sorted = sorted_by_frequency(input);
    let smallest_buckets = sorted[..3].iter();
    Ok(smallest_buckets.map(|(num, _)| num).product())
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EX).unwrap(), 186_276);
    }

    #[test]
    fn test_part_2() {
        assert_eq!(part_2(EX).unwrap(), 193_050);
    }
}
