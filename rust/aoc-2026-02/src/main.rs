use itertools::Itertools;
use std::cmp::Reverse;
use std::collections::HashMap;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

fn char_to_int(c: char) -> u64 {
    match c {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => 10000,
    }
}

fn read_input<P>(filename: P) -> Vec<u64>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .trim()
        .chars()
        .map(char_to_int)
        .collect()
}

fn distance(x: (&u64, &u64)) -> u64 {
    if x.0 >= x.1 {
        x.1 + 6 - x.0
    } else {
        x.1 - x.0
    }
}

fn part1(pg: Vec<u64>) -> u64 {
    [vec![0], pg.clone()]
        .concat()
        .iter()
        .zip(pg.iter())
        .map(|x| distance(x))
        .sum()
}

fn part2(pg: Vec<u64>) -> u64 {
    let mut all_distances: HashMap<u64, Vec<u64>> = HashMap::new();
    for i in 0..=5 {
        let mut ds: Vec<(u64, u64)> = (0..=5).map(|x: u64| (x, distance((&i, &x)))).collect();
        ds.sort_by_key(|(_, d)| Reverse(*d));

        all_distances.insert(i, ds.iter().map(|(x, _)| *x).collect());
    }

    let mut insts: HashMap<&u64, usize> = pg.iter().counts();

    let mut new_pg: Vec<u64> = vec![];

    let mut current: u64 = 0;

    while !insts.is_empty() {
        let possible = all_distances.get(&current).unwrap();
        for i in possible {
            if insts.get(i).unwrap_or(&0) > &0 {
                new_pg.push(i.clone());
                insts.entry(i).and_modify(|x| *x -= 1);
                if insts.get(i).unwrap_or(&0) == &0 {
                    insts.remove(i);
                }
                current = i.clone();
                break;
            }
        }
    }
    part1(new_pg)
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
        .map(|pg| (part1(pg.clone()), part2(pg)))
        .unwrap(),
    );
}
