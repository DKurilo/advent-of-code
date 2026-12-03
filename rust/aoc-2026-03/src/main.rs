use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

fn read_area<P>(filename: P) -> Vec<Vec<char>>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| x.chars().collect())
        .collect()
}

fn part1(area: Vec<Vec<char>>) -> i32 {
    let h: usize = area.len();
    let w: usize = area.first().expect("no data!").len();
    if area.iter().any(|xs| xs.len() != w) {
        panic!("different area");
    }
    let mut count: i32 = 0;
    for n in 1..(h.min(w)) {
        for i in 0..(w - n) {
            for j in 0..(h - n) {
                if area[j][i] == '#'
                    && area[j + n][i] == '#'
                    && area[j + n][i + n] == '#'
                    && area[j][i + n] == '#'
                {
                    count += 1;
                }
            }
        }
    }
    count
}

fn part2(area: Vec<Vec<char>>) -> i32 {
    let h: usize = area.len();
    let w: usize = area.first().expect("no data!").len();
    if area.iter().any(|xs| xs.len() != w) {
        panic!("different area");
    }
    let mut count: i32 = 0;
    for n in 1..(h.min(w)) {
        for m in 0..(h.min(w)) {
            if n + m >= w {
                continue;
            }
            for i in 0..(w - n - m) {
                for j in m..(h - n) {
                    if area[j][i] == '#'
                        && area[j + n][i + m] == '#'
                        && area[j + n - m][i + n + m] == '#'
                        && area[j - m][i + n] == '#'
                    {
                        count += 1;
                    }
                }
            }
        }
    }
    count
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
        .map(|input_path| read_area(input_path))
        .map(|area| (part1(area.clone()), part2(area)))
        .unwrap(),
    );
}
