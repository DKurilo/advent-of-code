use core::fmt;
use nom::Parser;
use nom::{
    branch::alt, bytes::complete::tag, character::complete::alpha1, character::complete::i64,
    combinator::map, sequence::pair, sequence::preceded, IResult,
};
use std::collections::HashMap;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

#[derive(Eq, PartialOrd, Ord, Debug, PartialEq, Clone, Hash)]
enum Instr {
    Is(String, i64, i64),
    From(String, i64, i64, String),
    Between(String, String, String),
}

impl fmt::Display for Instr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Instr::Is(name, x, y) => write!(f, "{0} is at {1},{2}", name, x, y),
            Instr::From(n1, x, y, n2) => write!(f, "{0} is {1:+},{2:+} from {3}", n1, x, y, n2),
            Instr::Between(n1, n2, n3) => write!(f, "{0} is between {1} and {2}", n1, n2, n3),
        }
    }
}

fn instr_knows(i: Instr) -> Vec<String> {
    match i {
        Instr::Is(n, _, _) => vec![n],
        Instr::From(n, _, _, n1) => vec![n, n1],
        Instr::Between(n, n1, n2) => vec![n, n1, n2],
    }
}

fn parse_name(input: &str) -> IResult<&str, String> {
    map(alpha1, |cs: &str| cs.to_string()).parse(input)
}

fn parse_is(input: &str) -> IResult<&str, Instr> {
    map(
        pair(
            parse_name,
            pair(preceded(tag(" is at "), i64), preceded(tag(","), i64)),
        ),
        |(name, (x, y))| Instr::Is(name, x, y),
    )
    .parse(input)
}

fn parse_from(input: &str) -> IResult<&str, Instr> {
    map(
        pair(
            parse_name,
            pair(
                preceded(tag(" is "), i64),
                pair(preceded(tag(","), i64), preceded(tag(" from "), parse_name)),
            ),
        ),
        |(name, (x, (y, from_name)))| Instr::From(name, x, y, from_name),
    )
    .parse(input)
}

fn parse_between(input: &str) -> IResult<&str, Instr> {
    map(
        pair(
            parse_name,
            pair(
                preceded(tag(" is between "), parse_name),
                preceded(tag(" and "), parse_name),
            ),
        ),
        |(name, (o1, o2))| Instr::Between(name, o1, o2),
    )
    .parse(input)
}

fn parse_instruction(input: &str) -> IResult<&str, Instr> {
    alt((parse_between, parse_is, parse_from)).parse(input)
}

fn read_instructions<P>(filename: P) -> Vec<Instr>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| parse_instruction(x).unwrap().1)
        .collect()
}

fn prepare_input(
    is: Vec<Instr>,
    place_name: String,
) -> (HashMap<String, usize>, Vec<Vec<i64>>, Vec<(i64, i64)>) {
    let mut ks_names: Vec<String> = is
        .clone()
        .iter()
        .flat_map(|i| instr_knows(i.clone()))
        .filter(|name| name != &place_name)
        .collect();
    ks_names.sort();
    ks_names.dedup();
    let mut ks_names_vec: Vec<String> = vec![place_name];
    ks_names_vec.extend(ks_names);
    let ks: HashMap<String, usize> = ks_names_vec
        .iter()
        .enumerate()
        .map(|(j, name)| (name.clone(), j))
        .collect();
    let mut mat: Vec<Vec<i64>> = Vec::new();
    let mut vals: Vec<(i64, i64)> = Vec::new();

    for i in is {
        let mut row: Vec<i64> = vec![0; ks.len()];
        match i {
            Instr::Is(name, x, y) => {
                let j = ks.get(&name).unwrap().clone();
                row[j] = 1;
                mat.push(row);
                vals.push((x, y));
            }
            Instr::From(name, dx, dy, name_from) => {
                let j = ks.get(&name).unwrap().clone();
                row[j] = 1;
                let k = ks.get(&name_from).unwrap().clone();
                row[k] = -1;
                mat.push(row);
                vals.push((dx, dy));
            }
            Instr::Between(n1, n2, n3) => {
                let in1 = ks.get(&n1).unwrap().clone();
                row[in1] = 2;
                let in2 = ks.get(&n2).unwrap().clone();
                row[in2] = -1;
                let in3 = ks.get(&n3).unwrap().clone();
                row[in3] = -1;
                mat.push(row);
                vals.push((0, 0));
            }
        }
    }

    eliminate(&mut mat, &mut vals);

    prepare_first_row(&mut mat, &mut vals);

    (ks, mat, vals)
}

fn eliminate(mat: &mut Vec<Vec<i64>>, vals: &mut Vec<(i64, i64)>) -> () {
    let mut h: usize = 0;
    let mut k: usize = 0;
    let m = mat.len();
    let n = mat[0].len();

    while h < m && k < n {
        let i_max = (h..m).max_by_key(|&i| mat[i][k].abs()).unwrap();

        if mat[i_max][k] == 0 {
            k += 1;
        } else {
            mat.swap(h, i_max);
            vals.swap(h, i_max);

            for i in (h + 1)..m {
                if mat[i][k] != 0 {
                    let f = mat[h][k].abs() / gcd(mat[i][k].abs(), mat[h][k].abs());
                    for j in 0..n {
                        mat[i][j] *= f;
                    }
                    vals[i].0 *= f;
                    vals[i].1 *= f;
                }

                let f = mat[i][k] / mat[h][k];
                mat[i][k] = 0;
                for j in (k + 1)..n {
                    mat[i][j] -= mat[h][j] * f;
                }
                vals[i].0 -= vals[h].0 * f;
                vals[i].1 -= vals[h].1 * f;
            }
            h += 1;
            k += 1;
        }
    }
}

fn prepare_first_row(mat: &mut Vec<Vec<i64>>, vals: &mut Vec<(i64, i64)>) -> () {
    let m = mat.len();
    let n = mat[0].len();
    let mut h: usize = 1;
    let mut k: usize = 1;

    while h < m && k < n {
        if mat[0][k] == 0 {
            k += 1;
        } else if mat[h].iter().take(k).any(|&x| x != 0) {
            h += 1;
        } else {
            let f = mat[h][k].abs() / gcd(mat[0][k].abs(), mat[h][k].abs());
            for j in 0..n {
                mat[0][j] *= f;
            }
            vals[0].0 *= f;
            vals[0].1 *= f;

            let f = mat[0][k] / mat[h][k];
            mat[0][k] = 0;
            for j in (k + 1)..n {
                mat[0][j] -= mat[h][j] * f;
            }
            vals[0].0 -= vals[h].0 * f;
            vals[0].1 -= vals[h].1 * f;
            h += 1;
            k += 1;
        }
    }
}

fn gcd(mut n: i64, mut m: i64) -> i64 {
    assert!(n != 0 && m != 0);
    while m != 0 {
        if m < n {
            std::mem::swap(&mut m, &mut n);
        }
        m %= n;
    }
    n
}

fn get_answer(place: &str, is: Vec<Instr>) -> String {
    let (ks, mat, vals): (HashMap<String, usize>, Vec<Vec<i64>>, Vec<(i64, i64)>) =
        prepare_input(is, place.to_string());
    // println!("{0:#?}\n{1:#?}\n{2:#?}", ks, mat, vals);
    let i = ks.get(place).unwrap().clone();
    let k = mat
        .iter()
        .enumerate()
        .filter(|(_j, coefs)| {
            coefs
                .iter()
                .enumerate()
                .all(|(l, &x)| l == i && x >= 1 || l != i && x == 0)
        })
        .next()
        .unwrap()
        .0;
    let f: i64 = mat[k][i];
    println!(
        "WTF {0} {1} {2}, {3}, {4}",
        k, i, mat[k][i], vals[k].0, vals[k].1
    );
    let (x, y) = vals[k];
    format!("{},{}", x / f, y / f)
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
        .map(|input_path| read_instructions(input_path))
        .map(|instrs| {
            (
                get_answer("SHOVEL", instrs.clone()),
                get_answer("X", instrs.clone()),
            )
        })
        .unwrap(),
    );
}
