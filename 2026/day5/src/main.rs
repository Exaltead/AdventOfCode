use std::collections::HashSet;

use aoc_lib::parse::read_line_input;
use regex::Regex;

fn main() {
    let input = read_line_input("input.txt");
    let commands = parse_commands(&input[0]);
    println!("Part 1: {}", part1(&commands));
    println!("Part 2: {}", part2(&commands))
}

#[derive(Debug)]
enum Command {
    Append { value: u64 },
    Multiply { value: u64 },
    Divide { value: u64 },
    Replace { from: String, with: String },
    Octal,
    Backspace,
}

fn parse_commands(input: &str) -> Vec<Command> {
    let re = Regex::new(r"\[(.*?)\]").unwrap();
    return re
        .captures_iter(input)
        .map(|capture| {
            let (_, [value]) = capture.extract();
            if value == "bksp" {
                return Command::Backspace;
            } else if value == "oct" {
                return Command::Octal;
            } else if value.contains("->") {
                let (f, s) = value.split_once("->").unwrap();
                return Command::Replace {
                    from: f.to_string(),
                    with: s.to_string(),
                };
            } else if value.contains("/") {
                return Command::Divide {
                    value: value.strip_prefix("/").unwrap().parse().unwrap(),
                };
            } else if value.contains("*") {
                return Command::Multiply {
                    value: value.strip_prefix("*").unwrap().parse().unwrap(),
                };
            }

            return Command::Append {
                value: value.parse().unwrap(),
            };
        })
        .collect();
}

fn apply_command(state: u64, command: &Command) -> u64 {
    match command {
        Command::Append { value } => return state * 10 + value,
        Command::Multiply { value } => state * value,
        Command::Divide { value } => state / value,
        Command::Replace { from, with } => {
            return state.to_string().replace(from, with).parse().unwrap();
        }
        Command::Octal => return (format!("{state:o}")).parse().unwrap(),
        Command::Backspace => state / 10,
    }
}

fn part1(commands: &[Command]) -> u64 {
    let mut set: HashSet<u64> = HashSet::new();
    seek(3, 0, &mut set, commands);

    return set.iter().sum();
}

fn part2(commands: &[Command]) -> u64 {
    let mut set: HashSet<u64> = HashSet::new();
    set.insert(0);
    seek_part2(&mut set, commands, 0);

    return set.iter().sum();
}

fn seek(
    remaining_depth: u64,
    current_state: u64,
    found_numbers: &mut HashSet<u64>,
    commands: &[Command],
) {
    if remaining_depth == 1 {
        for command in commands {
            found_numbers.insert(apply_command(current_state, command));
        }
        return;
    }
    for command in commands {
        seek(
            remaining_depth - 1,
            apply_command(current_state, &command),
            found_numbers,
            commands,
        );
    }
}

fn seek_part2(found_numbers: &mut HashSet<u64>, commands: &[Command], current_state: u64) {
    for command in commands {
        let result = apply_command(current_state, command);
        if result < 10000 && !found_numbers.contains(&result) {
            found_numbers.insert(result);
            seek_part2(found_numbers, commands, result);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn assert_apply() {
        assert_eq!(3, apply_command(0, &Command::Append { value: 3 }));
        assert_eq!(33, apply_command(3, &Command::Append { value: 3 }));
        assert_eq!(33, apply_command(11, &Command::Multiply { value: 3 }));
        assert_eq!(16, apply_command(118, &Command::Divide { value: 7 }));
        assert_eq!(2, apply_command(16, &Command::Divide { value: 7 }));
        assert_eq!(
            808,
            apply_command(
                101,
                &Command::Replace {
                    from: "1".to_string(),
                    with: "8".to_string()
                }
            )
        );
        assert_eq!(173, apply_command(123, &Command::Octal));
        assert_eq!(255, apply_command(173, &Command::Octal));
        assert_eq!(2, apply_command(26, &Command::Backspace));
        assert_eq!(0, apply_command(2, &Command::Backspace))
    }
}
