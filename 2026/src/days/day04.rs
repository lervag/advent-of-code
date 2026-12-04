use anyhow::Result;

fn shortest_pattern(barcode: &str) -> usize {
    (1..=barcode.len())
        .find(|&i| {
            (0..i).all(|j| {
                let mut seen = [false; 256];
                barcode
                    .as_bytes()
                    .iter()
                    .skip(j)
                    .step_by(i)
                    .filter(|&&b| b != b'?' && !std::mem::replace(&mut seen[b as usize], true))
                    .count()
                    <= 1
            })
        })
        .unwrap_or(0)
}

pub fn part_1(input: &str) -> Result<usize> {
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
