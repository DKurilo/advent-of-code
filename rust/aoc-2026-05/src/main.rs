use itertools::Itertools;
use nom::Parser;
use nom::{
    branch::alt, bytes::complete::tag, character::satisfy, character::streaming::i32,
    combinator::map, multi::separated_list1, sequence::delimited, sequence::pair,
    sequence::preceded, AsChar, IResult,
};
use std::collections::HashSet;
use std::env;
use std::fmt;
use std::fs;
use std::path;

#[derive(Debug, PartialEq, Clone)]
enum Button {
    Append(i32),
    Mul(i32),
    Div(i32),
    Rep(char, char),
    Oct(),
    Bksp(),
}

impl fmt::Display for Button {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Button::Append(x) => write!(f, "[{}]", x),
            Button::Mul(x) => write!(f, "[*{}]", x),
            Button::Div(x) => write!(f, "[/{}]", x),
            Button::Rep(x, y) => write!(f, "[{}->{}]", x, y),
            Button::Oct() => write!(f, "[oct]"),
            Button::Bksp() => write!(f, "[bksp]"),
        }
    }
}

fn parse_button_add(input: &str) -> IResult<&str, Button> {
    map(i32, Button::Append).parse(input)
}

fn parse_button_mul(input: &str) -> IResult<&str, Button> {
    map(preceded(tag("*"), i32), Button::Mul).parse(input)
}

fn parse_button_div(input: &str) -> IResult<&str, Button> {
    map(preceded(tag("/"), i32), Button::Div).parse(input)
}

fn parse_digit(input: &str) -> IResult<&str, char> {
    satisfy(AsChar::is_dec_digit).parse(input)
}

fn parse_button_rep(input: &str) -> IResult<&str, Button> {
    map(
        pair(parse_digit, preceded(tag("->"), parse_digit)),
        |(x, y)| Button::Rep(x, y),
    )
    .parse(input)
}

fn parse_button_oct(input: &str) -> IResult<&str, Button> {
    map(tag("oct"), |_| Button::Oct()).parse(input)
}

fn parse_button_bksp(input: &str) -> IResult<&str, Button> {
    map(tag("bksp"), |_| Button::Bksp()).parse(input)
}

fn parse_button(input: &str) -> IResult<&str, Button> {
    delimited(
        tag("["),
        alt((
            parse_button_rep,
            parse_button_add,
            parse_button_mul,
            parse_button_div,
            parse_button_oct,
            parse_button_bksp,
        )),
        tag("]"),
    )
    .parse(input)
}

fn parse_buttons(input: &str) -> IResult<&str, Vec<Button>> {
    separated_list1(tag(" "), parse_button).parse(input)
}

fn read_buttons<P>(filename: P) -> Vec<Button>
where
    P: AsRef<path::Path>,
{
    parse_buttons(fs::read_to_string(filename).unwrap().trim())
        .unwrap()
        .1
}

fn apply_button(x: &i32, b: &Button) -> i32 {
    match b {
        Button::Append(y) => x * 10 + y,
        Button::Mul(y) => x * y,
        Button::Div(y) => x / y,
        Button::Rep(c1, c2) => x
            .to_string()
            .chars()
            .map(|c| if c == *c1 { c2.clone() } else { c })
            .collect::<String>()
            .parse()
            .unwrap(),
        Button::Oct() => format!("{x:o}").parse().unwrap(),
        Button::Bksp() => {
            if *x < 10 {
                0
            } else {
                x / 10
            }
        }
    }
}

fn permutations_with_replacement_value_sum(bs: Vec<Button>, x: i32, n: i32) -> Vec<i32> {
    if n == 0 {
        return vec![x];
    }
    let xs: Vec<i32> = bs.iter().map(|b| apply_button(&x, &b)).collect();
    [
        vec![x],
        xs.iter()
            .flat_map(|&x1| permutations_with_replacement_value_sum(bs.clone(), x1, n - 1))
            .collect(),
    ]
    .concat()
}

fn part1(bs: Vec<Button>) -> i32 {
    let mut xs = permutations_with_replacement_value_sum(bs, 0, 3);
    xs.sort();
    xs.dedup();
    xs.iter().sum()
}

fn any_buttons_value_sum(bs: Vec<Button>, x: i32, n: i32) -> HashSet<i32> {
    let mut vals: HashSet<i32> = HashSet::new();
    let mut xs: Vec<i32> = vec![x];
    while !xs.is_empty() {
        for y in xs.clone() {
            vals.insert(y);
        }
        xs = xs
            .iter()
            .map(|y| bs.iter().map(|b| apply_button(&y, b)).collect::<Vec<i32>>())
            .concat();
        xs.retain(|y| *y <= n && !vals.contains(y));
    }
    vals
}

fn part2(bs: Vec<Button>) -> i32 {
    let q = vec![1, 2, 3]
        .iter()
        .collect::<Vec<&i32>>()
        .iter()
        .collect::<Vec<&&i32>>()
        .iter()
        .map(|x| x * 2);
    any_buttons_value_sum(bs, 0, 9999).iter().sum()
}

fn print_result<T: fmt::Display, U: fmt::Display>(x: (T, U)) {
    println!("{0} - {1}", x.0, x.1);
}

fn main() {
    print_result(
        path::absolute(
            env::args()
                .nth(1)
                .unwrap_or_else(|| String::from("./input")),
        )
        .map(|input_path| read_buttons(input_path))
        .map(|buttons| (part1(buttons.clone()), part2(buttons)))
        .unwrap(),
    );
}
