use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

#[derive(Debug, Clone)]
struct PassGenerator {
    seed: String,
    password_start: usize,
    password_length: usize,
}

fn read_input<P>(filename: P) -> PassGenerator
where
    P: AsRef<path::Path>,
{
    let ls: Vec<String> = fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| String::from(x))
        .collect();

    let seed = ls[0].split_once(": ").unwrap().1;
    let password_start: usize = ls[1].split_once(": ").unwrap().1.parse().unwrap();
    let password_legth: usize = ls[2].split_once(": ").unwrap().1.parse().unwrap();

    PassGenerator {
        seed: seed.to_string(),
        password_start: password_start,
        password_length: password_legth,
    }
}

fn part1(pg: PassGenerator) -> String {
    let mut pass: String = pg.seed;
    let mut n = 1;
    while pass.len() < pg.password_start + pg.password_length {
        let to_add = &pass.clone()[(n - 1)..(n + n - 1)];
        pass.extend(to_add.chars().rev());
        n += 1;
    }

    pass[(pg.password_start - 1)..(pg.password_start + pg.password_length - 1)].to_string()
}

// seed_length + n * (n - 1) / 2
// step = (1 + sqrt(1 + 8 * (x - seed_length)) / 2
fn step_by_position(pg: &PassGenerator, pos: usize) -> usize {
    (1 + (1 + 8 * (pos - (pg.seed.len()))).isqrt()) / 2
}

fn part2(pg: &PassGenerator) -> String {
    let mut pass: Vec<char> = Vec::new();
    for k in 0..pg.password_length {
        let mut i: usize = 100000000000000 + pg.password_start - 1 + k;
        while i >= pg.seed.len() {
            let step = step_by_position(pg, i);
            let step_start = (pg.seed.len() as usize) + step * (step - 1) / 2;
            i = step + step - 2 + step_start - i;
        }
        pass.push(pg.seed.chars().nth(i).unwrap());
    }

    pass.iter().collect()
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
        .map(|input_path| read_input(input_path))
        .map(|pg| (part1(pg.clone()), part2(&pg)))
        .unwrap(),
    );
}
