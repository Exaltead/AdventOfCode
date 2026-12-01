use std::fs;

pub fn read_line_input(fname: &str) -> Vec<String> {
    fs::read_to_string(&fname)
        .unwrap()
        .lines()
        .map(|t| t.to_owned())
        .collect()
}

//pub fn parse_line(parser: fn)