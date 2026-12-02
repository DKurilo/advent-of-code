use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

fn read_lines<P>(filename: P) -> Vec<String>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| String::from(x))
        .collect()
}

fn part1(lines: Vec<String>) -> String {
    lines
        .into_iter()
        .fold("1".to_string(), |acc, x| format!("{acc}{x}"))
}

fn part2(lines: Vec<String>) -> String {
    lines
        .into_iter()
        .fold("2".to_string(), |acc, x| format!("{acc}{x}"))
}

fn print_result<T: Display, U: Display>(x: (T, U)) {
    println!("{0} - {1}", x.0, x.1);
}

fn main() {
    print_result(
        path::absolute(
            env::args()
                .nth(1)
                .unwrap_or_else(|| String::from("./input")),
        )
        .map(|input_path| read_lines(input_path))
        .map(|lines: Vec<String>| (part1(lines.clone()), part2(lines)))
        .unwrap(),
    );
}
