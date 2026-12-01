use aoc_lib::prelude::*;

fn main() {
    let input: Vec<u64> = read_line_input("input.txt")
        .iter()
        .map(|f| f.parse::<u64>().unwrap())
        .collect();
    println!("Resilt part 1, v2: {}", with_timing(|| part1(&input)));
    println!("Result part 2, v2: {}", with_timing(|| part2(&input)));
}

fn part1(input: &[u64]) -> u64 {
    Histogram::from(input)
        .ordered_iter()
        .rev()
        .take(3)
        .fold(1, |acc, (val, _)| acc * val)
}
fn part2(input: &[u64]) -> u64 {
    Histogram::from(input)
        .ordered_iter()
        .take(3)
        .fold(1, |acc, (val, _)| acc * val)
}
