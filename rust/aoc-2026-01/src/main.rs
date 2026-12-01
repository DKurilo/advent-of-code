use std::cmp::Reverse;
use std::collections::HashMap;
use std::env;
use std::fs;
use std::io;
use std::io::BufRead;
use std::path;

fn read_lines<P>(filename: P) -> io::Result<io::Lines<io::BufReader<fs::File>>>
where
    P: AsRef<path::Path>,
{
    let file = fs::File::open(filename)?;
    io::Result::Ok(io::BufReader::new(file).lines())
}

fn common_solution<T: Ord>(p: fn(i32) -> T, xs: Vec<i32>) -> i32 {
    let mut m: HashMap<&i32, i32> = HashMap::new();
    for x in &xs {
        match m.get(x) {
            Some(n) => m.insert(x, n + 1),
            _ => m.insert(x, 1),
        };
    }
    let mut pairs: Vec<(&i32, i32)> = m.into_iter().collect();
    pairs.sort_unstable_by_key(|x| p(x.1));
    pairs
        .iter()
        .take(3)
        .into_iter()
        .map(|x| x.0)
        .into_iter()
        .product()
}

fn part1(xs: Vec<i32>) -> i32 {
    common_solution(Reverse, xs)
}

fn part2(xs: Vec<i32>) -> i32 {
    common_solution(|x| x, xs)
}

fn main() {
    let input_rel_path = env::args()
        .nth(1)
        .unwrap_or_else(|| String::from("./input"));

    let result = path::absolute(input_rel_path)
        .and_then(|input_path| {
            read_lines(input_path).map(|lines| lines.map_while(io::Result::ok).collect())
        })
        .map(|lines: Vec<String>| {
            lines
                .iter()
                .map(|s| match s.parse::<i32>() {
                    Result::Ok(x) => x,
                    _ => 0,
                })
                .collect::<Vec<i32>>()
        })
        .map(|xs: Vec<i32>| (part1(xs.clone()), part2(xs)));

    match result {
        io::Result::Ok((x, y)) => println!("{x} - {y}"),
        io::Result::Err(err) => println!("something is wrong!\n{0}", err),
    }
}
