use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

fn read_lines<P>(filename: P) -> Vec<Vec<char>>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| x.chars().collect())
        .collect()
}

fn infer_first(code: &Vec<char>, size: usize) -> Option<Vec<char>> {
    let mut pattern = vec!['?'; size];
    let mut j: usize = 0;
    for &c in code {
        if c == '?' {
            j = (j + 1) % size;
            continue;
        }
        if pattern[j] == '?' {
            pattern[j] = c;
            j = (j + 1) % size;
            continue;
        }
        if pattern[j] != c {
            return Option::None;
        }
        j = (j + 1) % size;
    }

    return Option::Some(
        pattern
            .iter()
            .map(|&c| if c == '?' { 'r' } else { c })
            .collect(),
    );
}

fn shortest_sequence(code: &Vec<char>) -> Vec<char> {
    for i in 1..code.len() {
        let pattern = infer_first(code, i);
        if pattern.is_some() {
            // println!(
            //     "for {0} and size {1} found {2}",
            //     code.into_iter().collect::<String>(),
            //     i,
            //     pattern.clone().unwrap().iter().collect::<String>()
            // );
            return pattern.unwrap();
        }
    }
    code.clone()
}

fn part1(codes: Vec<Vec<char>>) -> usize {
    codes.iter().map(|code| shortest_sequence(code).len()).sum()
}

fn part2(codes: Vec<Vec<char>>) -> usize {
    shortest_sequence(&codes.concat()).len()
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
        .map(|codes| (part1(codes.clone()), part2(codes)))
        .unwrap(),
    );
}
