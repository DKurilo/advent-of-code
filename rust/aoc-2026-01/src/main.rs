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

fn part1(xs: Vec<i64>) -> i64 {
    let mut m: HashMap<&i64, i64> = HashMap::new();
    for x in &xs {
        match m.get(x) {
            Some(n) => m.insert(x, n + 1),
            _ => m.insert(x, 1),
        };
    }
    let mut pairs: Vec<(&i64, i64)> = m.into_iter().collect();
    pairs.sort_by_key(|x| Reverse(x.1));
    pairs
        .iter()
        .take(3)
        .into_iter()
        .map(|x| x.0)
        .into_iter()
        .product()
}

fn part2(xs: Vec<i64>) -> i64 {
    let mut m: HashMap<&i64, i64> = HashMap::new();
    for x in &xs {
        match m.get(x) {
            Some(n) => m.insert(x, n + 1),
            _ => m.insert(x, 1),
        };
    }
    let mut pairs: Vec<(&i64, i64)> = m.into_iter().collect();
    pairs.sort_by_key(|x| x.1);
    pairs
        .iter()
        .take(3)
        .into_iter()
        .map(|x| x.0)
        .into_iter()
        .product()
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
                .map(|s| match s.parse::<i64>() {
                    Result::Ok(x) => x,
                    _ => 0,
                })
                .collect::<Vec<i64>>()
        })
        .map(|xs: Vec<i64>| (part1(xs.clone()), part2(xs)));

    match result {
        io::Result::Ok((x, y)) => println!("{x} - {y}"),
        io::Result::Err(err) => println!("something is wrong!\n{0}", err),
    }
}
