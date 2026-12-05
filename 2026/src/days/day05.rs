use std::collections::VecDeque;

use anyhow::Result;

use itertools::Itertools;
use sscanf::{FromScanf, sscanf};

#[derive(FromScanf, Debug)]
enum Button<'a> {
    #[sscanf(format = "[{n}]")]
    Append { n: usize },

    #[sscanf(format = "[*{n}]")]
    Multiply { n: usize },

    #[sscanf(format = "[/{n}]")]
    Divide { n: usize },

    #[sscanf(format = "[{n}->{m}]")]
    Replace { n: &'a str, m: &'a str },

    #[sscanf(format = "[oct]")]
    Octal,

    #[sscanf(format = "[bksp]")]
    Backspace,
}

impl std::fmt::Display for Button<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Button::Append { n } => write!(f, "[{n}]"),
            Button::Multiply { n } => write!(f, "[*{n}]"),
            Button::Divide { n } => write!(f, "[/{n}]"),
            Button::Replace { n, m } => write!(f, "[{n}->{m}]"),
            Button::Octal => write!(f, "[oct]"),
            Button::Backspace => write!(f, "[bksp]"),
        }
    }
}

impl Button<'_> {
    fn press(&self, value: usize) -> usize {
        let new_value = match self {
            Button::Append { n } => {
                let digits = n.checked_ilog10().map_or(1, |d| d + 1);
                n + value * 10usize.pow(digits)
            }
            Button::Multiply { n } => n * value,
            Button::Divide { n } => value / n,
            Button::Replace { n, m } => value.to_string().replace(n, m).parse().unwrap(),
            Button::Octal => format!("{value:o}").parse().unwrap(),
            Button::Backspace => value / 10,
        };

        if new_value > 9999 { value } else { new_value }
    }
}

fn parse(input: &str) -> Vec<Button<'_>> {
    input
        .split_whitespace()
        .map(|s| sscanf!(s, "{Button}").unwrap())
        .collect()
}

pub fn part_1(input: &str) -> Result<usize> {
    let buttons: Vec<Button> = parse(input);

    Ok((0..=3)
        .flat_map(|k| itertools::repeat_n(buttons.iter(), k).multi_cartesian_product())
        .map(|s| s.iter().fold(0, |acc, b| b.press(acc)))
        .unique()
        .sum())
}

pub fn part_2(input: &str) -> Result<usize> {
    let buttons: Vec<Button> = parse(input);

    let mut seen = [false; 10_000];
    let mut explore = Vec::from([0]);

    while let Some(top) = explore.pop() {
        for b in &buttons {
            let x = b.press(top);
            if !seen[x] && !explore.contains(&x) {
                explore.push(x);
            }
        }

        seen[top] = true;
    }

    Ok((0..10_000).filter(|&i| seen[i]).sum())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn press_button(value: usize, button: &str) -> usize {
        let b = sscanf!(button, "{Button}").unwrap();
        b.press(value)
    }

    #[test]
    fn test_buttons() {
        assert_eq!(press_button(0, "[9]"), 9);
        assert_eq!(press_button(9, "[9]"), 99);
        assert_eq!(press_button(99, "[3]"), 993);
        assert_eq!(press_button(99, "[/3]"), 33);
        assert_eq!(press_button(11, "[*3]"), 33);
        assert_eq!(press_button(118, "[/7]"), 16);
        assert_eq!(press_button(16, "[/7]"), 2);
        assert_eq!(press_button(118, "[bksp]"), 11);
        assert_eq!(press_button(11, "[bksp]"), 1);
        assert_eq!(press_button(1, "[bksp]"), 0);
        assert_eq!(press_button(0, "[bksp]"), 0);
        assert_eq!(press_button(123, "[oct]"), 173);
        assert_eq!(press_button(173, "[oct]"), 255);
        assert_eq!(press_button(101, "[1->8]"), 808);
    }

    #[test]
    fn test_part_1() {
        assert_eq!(part_1("[9] [*9] [/2] [1->9] [oct] [bksp]").unwrap(), 4268);
    }

    #[test]
    fn test_part_2() {
        assert_eq!(
            part_2("[9] [*9] [/2] [1->9] [oct] [bksp]").unwrap(),
            35_332_647
        );
    }
}


