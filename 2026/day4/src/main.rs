use aoc_lib::{parse::read_line_input, timer::with_timing};

fn main() {
    let lines = read_line_input("input.txt");

    /*println!(
        "Repeats: {}",
        validate(
            &"rbgr?grbg".chars().collect::<Vec<char>>(),
            &"rbg".chars().collect::<Vec<char>>()
        )
    )*/

    //println!("Shortest slice {}", shortest_instruction("o??v???y"));
    println!("Part 1: {}", part1(&lines));
    println!("Part 2: {}", part2(&lines))
}

fn part1(inputs: &[String]) -> usize {
    inputs
        .iter()
        .map(|f| {
            let val = shortest_instruction(&f);
            //println!("Optimized {} to {}", f, val);
            return val;
        })
        .sum()
}

fn part2(inputs: &[String]) -> usize {
    let full_barcode = inputs.join("");
    return with_timing(|| shortest_instruction(&full_barcode));
}

fn shortest_instruction(input: &str) -> usize {
    let chars: Vec<char> = input.chars().collect();
    for length in 1..chars.len() {
        let repeat_slice = &chars[0..length];

        //println!("Trying: {:?}", repeat_slice);
        if let Some(candidate) = fill_in_jokers(&repeat_slice, &chars) {
            //println!("Optimal: {:?}", candidate);
            if validate(&chars, &candidate) {
                return length;
            }
        }
    }
    return chars.len();
}

fn fill_in_jokers(repeat_candidate: &[char], input: &[char]) -> Option<Vec<char>> {
    let mut realized_repeat: Vec<char> = Vec::new();
    for i in 0..repeat_candidate.len() {
        let char = repeat_candidate[i];
        if char != '?' {
            realized_repeat.push(char);
            continue;
        }
        if let Some(guess) = find_free_character(&input, i, repeat_candidate.len()) {
            realized_repeat.push(guess);
        } else {
            // No possible guess
            return None;
        }
    }

    Some(realized_repeat)
}

fn find_free_character(chars: &[char], index: usize, repeat_length: usize) -> Option<char> {
    if chars[index] != '?' {
        panic!("Bug! {} at {} in {:?}", chars[index], index, chars)
    }

    for i in (index + repeat_length..chars.len()).step_by(repeat_length) {
        if chars[i] == '?' {
            continue;
        }
        return Some(chars[i]);
        /*if chars[i] == chars[index] {
            return Some(chars[index]);
        }
        return None;*/
    }

    return Some('r');
}

fn validate(input: &[char], repeat: &[char]) -> bool {
    for i in 0..input.len() {
        let target_value = input[i];
        if target_value == '?' {
            continue;
        }

        let compare_value = repeat[i % repeat.len()];

        if compare_value != target_value {
            return false;
        }
    }

    return true;
}
