use anyhow::Result;

struct Situation {
    seed: String,
    start: usize,
    length: usize,
}

fn parse(input: &str) -> Situation {
    let lines: Vec<&str> = input
        .lines()
        .map(|line| line.split_once(": ").unwrap().1)
        .collect();

    let seed = lines[0].to_string();
    let start = lines[1].parse().unwrap();
    let length = lines[2].parse().unwrap();

    Situation {
        seed,
        start,
        length,
    }
}
//
// fn get_password_slow(s: Situation) -> String {
//     let mut n = 1;
//     let mut extended = s.seed;
//
//     while extended.len() < s.start + s.length {
//         let extension: String = extended[n - 1..2 * n - 1].chars().rev().collect();
//         extended += &extension;
//         n += 1;
//     }
//
//     extended[s.start - 1..s.start + s.length - 1].to_string()
// }

fn get_step_from_index(index: usize, n: usize) -> usize {
    if index < n {
        return 0;
    }

    // This solves for integer k such that
    //
    //   index = n + k*(k-1)/2
    //   k^2 - k - 2*(index - n) = 0
    (1 + 8 * (index - n)).isqrt().div_ceil(2)
}

fn get_value_from_index(index: usize, n: usize) -> usize {
    if index < n {
        return index;
    }

    let k = get_step_from_index(index, n);
    let offset = index - n - k * (k - 1) / 2;
    let value = 2 * (k - 1) - offset;

    if value < n {
        return value;
    }

    get_value_from_index(value, n)
}

fn get_password(s: &Situation) -> String {
    //  seed
    //  N <- seed.len
    //  0..N-1
    //
    //  n = k
    //    len_k = N + sum_j=1^k j = N + k*(k+1)/2
    //    index_0 = len_k - k = N + k*(k-1)/2
    //    index_j = index_0 + j (for j = 0..k-1)
    //
    //    value_0 = 2*(k-1)
    //    value_j = 2*(k-1) - j (for j = 0..k-1)
    //
    let bytes = s.seed.as_bytes();
    let n = s.seed.len();

    (s.start - 1..s.start + s.length - 1)
        .map(|i| bytes[get_value_from_index(i, n)] as char)
        .collect()
}

pub fn part_1(input: &str) -> Result<String> {
    let s = parse(input);
    let pass = get_password(&s);

    Ok(pass)
}

pub fn part_2(input: &str) -> Result<String> {
    let add: usize = 100_000_000_000_000;
    let bad_s = parse(input);
    let s = Situation {
        start: add + bad_s.start,
        ..bad_s
    };

    let pass = get_password(&s);
    Ok(pass)
}

#[cfg(test)]
mod tests {
    use super::*;

    const EX: &str = "\
Seed: abcde
Password start: 60
Password length: 8
";

    #[test]
    fn test_part_1() {
        assert_eq!(part_1(EX).unwrap(), "dceacbed");
    }

    #[test]
    fn test_get_step_from_index() {
        assert_eq!(get_step_from_index(5, 5), 1);
        assert_eq!(get_step_from_index(6, 5), 2);
        assert_eq!(get_step_from_index(11, 5), 4);
        assert_eq!(get_step_from_index(23, 5), 6);
        assert_eq!(get_step_from_index(27, 5), 7);
        assert_eq!(get_step_from_index(33, 5), 8);
        assert_eq!(get_value_from_index(5, 5), 0);
        assert_eq!(get_value_from_index(6, 5), 2);
        assert_eq!(get_value_from_index(11, 5), 2);
        assert_eq!(get_value_from_index(23, 5), 1);
        assert_eq!(get_value_from_index(29, 5), 3);
        assert_eq!(get_value_from_index(33, 5), 3);
    }

    #[test]
    fn test_part_2() {
        // assert_eq!(part_2(EX).unwrap(), "dceacbed");
        assert_eq!(part_2(EX).unwrap(), "edebcaac");
    }
}
