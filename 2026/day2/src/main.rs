use aoc_lib::prelude::*;

fn main() {
    let input = &read_line_input("input.txt")[0];

    println!("Part 1: result {}", part1(input));

    println!("part 2: result {}", part1(&part2(input)));
}

fn part1(input: &str) -> usize {
    let repeat_instructions: Vec<char> = "roygbvroygbv".chars().collect();

    let (result, _) = input.chars().fold((0, 0), |(acc, index), cha| {
        if repeat_instructions[index] == cha {
            return (acc + 6, index);
        }

        let hop = repeat_instructions[index..]
            .iter()
            .position(|&r| r == cha)
            .unwrap();

        return (acc + hop, (index + hop) % 6);
    });

    result
}

fn find_distance_ordering(cha: char) -> Vec<char> {
    let repeat_instructions: Vec<char> = "roygbvroygbv".chars().collect();

    repeat_instructions
        .iter()
        .skip_while(|&c| *c == cha)
        .take(5)
        .map(|f| *f)
        .collect::<Vec<char>>()
        .iter()
        .rev()
        .map(|f| *f)
        .collect()
}
fn all_letters_used(hist: &Histogram<char>) -> bool {
    hist.ordered_iter().all(|(_, v)| v == 0)
}

fn part2(input: &str) -> String {
    let input_chars = input.chars().collect::<Vec<_>>();
    let mut histogram = Histogram::from(&input_chars);

    let mut current = 'r';
    let mut acc = "".to_string();
    while !all_letters_used(&histogram) {
        let current_letter_count = histogram[current];
        let repeat = current
            .to_string()
            .repeat(current_letter_count.try_into().unwrap());
        acc += &repeat;
        histogram.clear_at(&current);

        for c in find_distance_ordering(current) {
            if histogram[c] > 0 {
                current = c;
                break;
            }
        }
    }

    return acc;
}
