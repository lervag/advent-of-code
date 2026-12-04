use anyhow::Result;

const COLORS: [char; 6] = ['r', 'o', 'y', 'g', 'b', 'v'];

fn matches(barcode: &str, pattern: &str) -> bool {
    barcode
        .chars()
        .zip(pattern.chars().cycle())
        .all(|(b, c)| b == '?' || b == c)
}

fn shortest_pattern(barcode: &str) -> usize {
    let mut candidates = vec![String::new()];

    for (i, ch) in barcode.chars().enumerate() {
        let letters: &[char] = if ch == '?' { &COLORS } else { &[ch] };
        candidates = candidates
            .iter()
            .flat_map(|s| letters.iter().map(move |l| format!("{s}{l}")))
            .collect();
        if candidates.iter().any(|p| matches(barcode, p)) {
            return i + 1;
        }
    }

    barcode.len()
}

pub fn part_1(input: &str) -> Result<usize> {
    // input is 4030 barcodes
    Ok(input.lines().map(shortest_pattern).sum())
}

pub fn part_2(input: &str) -> Result<usize> {
    Ok(shortest_pattern(&input.replace('\n', "")))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_part_1() {
        assert_eq!(shortest_pattern("rgbrgbrgbr"), 3);
        assert_eq!(shortest_pattern("?rv"), 2);
        assert_eq!(shortest_pattern("o??v???y"), 5);
        assert_eq!(shortest_pattern("??bg?v??"), 4);
        assert_eq!(shortest_pattern("??b?????"), 1);
        assert_eq!(shortest_pattern("???"), 1);
        assert_eq!(
            part_1(
                "\
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"
            )
            .unwrap(),
            16
        );
    }

    #[test]
    fn test_part_2() {
        assert_eq!(
            part_2(
                "\
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
"
            )
            .unwrap(),
            16
        );
    }
}
