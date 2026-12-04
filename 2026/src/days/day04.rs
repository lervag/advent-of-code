use anyhow::Result;
use fxhash::FxHashSet;

fn shortest_pattern(barcode: &str) -> usize {
    let bytes = barcode.as_bytes();

    for i in 1..=barcode.len() {
        if (0..i).all(|j| {
            bytes
                .iter()
                .skip(j)
                .step_by(i)
                .filter(|&&b| b != b'?')
                .collect::<FxHashSet<_>>()
                .len()
                <= 1
        }) {
            return i;
        }
    }

    0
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
