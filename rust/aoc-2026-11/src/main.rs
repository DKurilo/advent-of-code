use nom::{
    branch::alt,
    bytes::complete::tag,
    character::complete::i64,
    combinator::map,
    sequence::{pair, preceded, terminated},
    IResult, Parser,
};
use std::env;
use std::{collections::HashMap, path};
use std::{fmt::Display, fs};

#[derive(Debug, PartialEq, Hash, Clone)]
enum OpBool {
    Gt { n: i64 },
    Lt { n: i64 },
}

fn run_op_bool(acc: i64, op: &OpBool) -> bool {
    match op {
        OpBool::Gt { n } => &acc > n,
        OpBool::Lt { n } => &acc < n,
    }
}

fn parse_op_bool(input: &str) -> IResult<&str, OpBool> {
    map(pair(alt((tag("acc > "), tag("acc < "))), i64), |(op, n)| {
        if op == "acc > " {
            OpBool::Gt { n }
        } else {
            OpBool::Lt { n }
        }
    })
    .parse(input)
}

#[derive(Debug, PartialEq, Hash, Clone)]
enum OpInt {
    Add { n: i64 },
    Sub { n: i64 },
}

fn run_op_int(acc: i64, op: &OpInt) -> i64 {
    match op {
        OpInt::Add { n } => acc + n,
        OpInt::Sub { n } => n - acc,
    }
}

fn parse_add_op(input: &str) -> IResult<&str, OpInt> {
    map(terminated(i64, tag(" - acc")), |n| OpInt::Sub { n }).parse(input)
}

fn parse_sub_op(input: &str) -> IResult<&str, OpInt> {
    map(preceded(tag("acc + "), i64), |n| OpInt::Add { n }).parse(input)
}

fn parse_op_int(input: &str) -> IResult<&str, OpInt> {
    alt((parse_add_op, parse_sub_op)).parse(input)
}

#[derive(Debug, PartialEq, Hash, Clone)]
enum St {
    Let { op: OpInt },
    If { op_cond: OpBool, op_let: OpInt },
}

fn run_st(acc: i64, st: &St) -> i64 {
    match st {
        St::Let { op } => run_op_int(acc, op),
        St::If { op_cond, op_let } => {
            if run_op_bool(acc, op_cond) {
                run_op_int(acc, op_let)
            } else {
                acc
            }
        }
    }
}

fn parse_sts(input: &str) -> IResult<&str, St> {
    preceded(
        tag("acc = "),
        alt((
            map(
                pair(parse_op_int, preceded(tag(" if "), parse_op_bool)),
                |(op_let, op_cond)| St::If { op_cond, op_let },
            ),
            map(parse_op_int, |op| St::Let { op }),
        )),
    )
    .parse(input)
}

fn run_code(acc_start: i64, sts: &Vec<St>) -> i64 {
    let mut acc = acc_start;
    for st in sts {
        acc = run_st(acc, st);
    }
    acc
}

fn read_code<P>(filename: P) -> Vec<St>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| parse_sts(x).unwrap().1)
        .collect()
}

#[derive(Debug, PartialEq, Hash, Clone, Eq)]
enum RangeEnd {
    Open,
    Include { n: i64 },
    Exclude { n: i64 },
}

fn apply_op_to_range_end<F: Fn(i64) -> i64>(f: F, range_end: &RangeEnd) -> RangeEnd {
    match range_end {
        RangeEnd::Open => RangeEnd::Open,
        RangeEnd::Include { n } => RangeEnd::Include { n: f(*n) },
        RangeEnd::Exclude { n } => RangeEnd::Exclude { n: f(*n) },
    }
}

#[derive(Debug, PartialEq, Hash, Clone, Eq)]
struct Range {
    left_end: RangeEnd,
    right_end: RangeEnd,
    ways: i64,
}

fn show_range(range: &Range) -> String {
    match (range.left_end.clone(), range.right_end.clone()) {
        (RangeEnd::Open, RangeEnd::Open) => format!("(inf, inf):{0}", range.ways),
        (RangeEnd::Open, RangeEnd::Include { n }) => format!("(inf, {0}]:{1}", n, range.ways),
        (RangeEnd::Open, RangeEnd::Exclude { n }) => format!("(inf, {0}):{1}", n, range.ways),
        (RangeEnd::Include { n }, RangeEnd::Open) => format!("[{0}, inf):{1}", n, range.ways),
        (RangeEnd::Exclude { n }, RangeEnd::Open) => format!("({0}, inf):{1}", n, range.ways),
        (RangeEnd::Include { n: n1 }, RangeEnd::Exclude { n: n2 }) => {
            format!("[{0}, {1}):{2}", n1, n2, range.ways)
        }
        (RangeEnd::Include { n: n1 }, RangeEnd::Include { n: n2 }) => {
            format!("[{0}, {1}]:{2}", n1, n2, range.ways)
        }
        (RangeEnd::Exclude { n: n1 }, RangeEnd::Exclude { n: n2 }) => {
            format!("({0}, {1}):{2}", n1, n2, range.ways)
        }
        (RangeEnd::Exclude { n: n1 }, RangeEnd::Include { n: n2 }) => {
            format!("({0}, {1}]:{2}", n1, n2, range.ways)
        }
    }
}

fn number_in_range(x: i64, range: &Range) -> bool {
    match (&range.left_end, &range.right_end) {
        (RangeEnd::Open, RangeEnd::Open) => true,
        (RangeEnd::Open, RangeEnd::Include { n }) => &x <= n,
        (RangeEnd::Open, RangeEnd::Exclude { n }) => &x < n,
        (RangeEnd::Include { n }, RangeEnd::Open) => &x >= n,
        (RangeEnd::Exclude { n }, RangeEnd::Open) => &x > n,
        (RangeEnd::Include { n: n1 }, RangeEnd::Exclude { n: n2 }) => &x >= n1 && &x < n2,
        (RangeEnd::Include { n: n1 }, RangeEnd::Include { n: n2 }) => &x >= n1 && &x <= n2,
        (RangeEnd::Exclude { n: n1 }, RangeEnd::Exclude { n: n2 }) => &x > n1 && &x < n2,
        (RangeEnd::Exclude { n: n1 }, RangeEnd::Include { n: n2 }) => &x > n1 && &x <= n2,
    }
}

fn number_greater_than_range(x: i64, range: &Range) -> bool {
    match &range.right_end {
        RangeEnd::Open => false,
        RangeEnd::Include { n } => &x > n,
        RangeEnd::Exclude { n } => &x >= n,
    }
}

fn number_lesser_than_range(x: i64, range: &Range) -> bool {
    match &range.left_end {
        RangeEnd::Open => false,
        RangeEnd::Include { n } => &x < n,
        RangeEnd::Exclude { n } => &x <= n,
    }
}

fn run_op_bool_range(range: &Range, op: &OpBool) -> (Vec<Range>, Vec<Range>) {
    match op {
        OpBool::Gt { n } => {
            if number_in_range(*n, range)
                && (range.right_end == RangeEnd::Open || n < &get_n(&range.right_end).unwrap())
            {
                (
                    vec![Range {
                        right_end: RangeEnd::Include { n: n.clone() },
                        ..range.clone()
                    }],
                    vec![Range {
                        left_end: RangeEnd::Exclude { n: n.clone() },
                        ..range.clone()
                    }],
                )
            } else if number_lesser_than_range(*n, range) {
                (Vec::new(), vec![range.clone()])
            } else {
                (vec![range.clone()], Vec::new())
            }
        }
        OpBool::Lt { n } => {
            if number_in_range(*n, range)
                && (range.left_end == RangeEnd::Open || n > &get_n(&range.left_end).unwrap())
            {
                (
                    vec![Range {
                        left_end: RangeEnd::Include { n: n.clone() },
                        ..range.clone()
                    }],
                    vec![Range {
                        right_end: RangeEnd::Exclude { n: n.clone() },
                        ..range.clone()
                    }],
                )
            } else if number_greater_than_range(*n, range) {
                (Vec::new(), vec![range.clone()])
            } else {
                (vec![range.clone()], Vec::new())
            }
        }
    }
}

fn run_op_int_range(range: &Range, op: &OpInt) -> Range {
    match op {
        OpInt::Add { n } => Range {
            left_end: apply_op_to_range_end(|x| x + *n, &range.left_end),
            right_end: apply_op_to_range_end(|x| x + *n, &range.right_end),
            ways: range.ways,
        },
        OpInt::Sub { n } => Range {
            left_end: apply_op_to_range_end(|x| *n - x, &range.right_end),
            right_end: apply_op_to_range_end(|x| *n - x, &range.left_end),
            ways: range.ways,
        },
    }
}

fn run_st_range(range: &Range, st: &St) -> Vec<Range> {
    match st {
        St::Let { op } => vec![run_op_int_range(range, op)],
        St::If { op_cond, op_let } => {
            let (false_ranges, true_ranges) = run_op_bool_range(range, op_cond);
            let mut ranges: Vec<Range> = false_ranges.clone();
            ranges.extend(true_ranges.iter().map(|r| run_op_int_range(r, op_let)));
            ranges
        }
    }
}

fn get_n(re: &RangeEnd) -> Option<i64> {
    match re {
        RangeEnd::Open => Option::None,
        RangeEnd::Include { n } | RangeEnd::Exclude { n } => Option::Some(n.clone()),
    }
}

#[derive(Debug, PartialEq, Eq, Hash, Clone)]
enum REPoint {
    LeftInf,
    LeftOf { n: i64 },
    FullOnLeft { n: i64 },
    FullOnRight { n: i64 },
    RightOf { n: i64 },
    RightInf,
}

fn repoint_sort_key(rep: &REPoint) -> (i64, i64, i64) {
    match rep {
        REPoint::LeftInf => (0, 0, 0),
        REPoint::LeftOf { n } => (1, *n, 0),
        REPoint::FullOnLeft { n } => (1, *n, 1),
        REPoint::FullOnRight { n } => (1, *n, 3),
        REPoint::RightOf { n } => (1, *n, 4),
        REPoint::RightInf => (2, 0, 0),
    }
}

fn add_weighted_ranges(ranges: &Vec<Range>) -> Vec<Range> {
    let mut re_vecs: HashMap<REPoint, (i64, i64)> = HashMap::new();
    for r in ranges {
        let rep_left = match r.left_end {
            RangeEnd::Open => REPoint::LeftInf,
            RangeEnd::Include { n } => REPoint::FullOnLeft { n },
            RangeEnd::Exclude { n } => REPoint::RightOf { n },
        };

        re_vecs
            .entry(rep_left)
            .and_modify(|(adds, _subs)| {
                *adds = *adds + r.ways;
            })
            .or_insert((r.ways, 0));

        let rep_right = match r.right_end {
            RangeEnd::Open => REPoint::RightInf,
            RangeEnd::Include { n } => REPoint::FullOnRight { n },
            RangeEnd::Exclude { n } => REPoint::LeftOf { n },
        };

        re_vecs
            .entry(rep_right)
            .and_modify(|(_adds, subs)| {
                *subs = *subs + r.ways;
            })
            .or_insert((0, r.ways));
    }

    let mut points: Vec<(REPoint, (i64, i64))> = re_vecs.into_iter().collect();
    points.sort_by_key(|(rep, _w)| repoint_sort_key(rep));

    let mut acc: i64 = 0;
    let mut left_range_end: Option<RangeEnd> = Option::None;
    let mut result: Vec<Range> = Vec::new();
    for (rep, (add, sub)) in points {
        if left_range_end.is_none() {
            match rep {
                REPoint::LeftInf => {
                    acc += add;
                    left_range_end = Option::Some(RangeEnd::Open);
                }
                REPoint::LeftOf { n: _ } => {
                    panic!("shouldn't start from end {0:?}, {1}", rep, acc);
                }
                REPoint::FullOnLeft { n } => {
                    acc += add;
                    left_range_end = Option::Some(RangeEnd::Include { n });
                }
                REPoint::FullOnRight { n: _ } => {
                    panic!("shouldn't start from full end {0:?}, {1}", rep, acc);
                }
                REPoint::RightOf { n } => {
                    acc += add;
                    left_range_end = Option::Some(RangeEnd::Exclude { n });
                }
                REPoint::RightInf => {
                    panic!("shouldn't start from +inf");
                }
            }
        } else {
            match rep {
                REPoint::LeftInf => {
                    panic!("shouldn't end from -inf");
                }
                REPoint::LeftOf { n } => {
                    result.push(Range {
                        left_end: left_range_end.unwrap(),
                        right_end: RangeEnd::Exclude { n },
                        ways: acc,
                    });
                    acc -= sub;
                    left_range_end = if acc == 0 {
                        Option::None
                    } else {
                        Option::Some(RangeEnd::Include { n })
                    };
                }
                REPoint::FullOnLeft { n } => {
                    let left_range_end_unwrap = left_range_end.clone().unwrap();
                    let mb_prev_n = get_n(&left_range_end_unwrap);
                    if mb_prev_n.is_none() || mb_prev_n.unwrap() != n {
                        result.push(Range {
                            left_end: left_range_end_unwrap,
                            right_end: RangeEnd::Exclude { n },
                            ways: acc,
                        });
                    }
                    acc += add;
                    left_range_end = Option::Some(RangeEnd::Include { n });
                }
                REPoint::FullOnRight { n } => {
                    result.push(Range {
                        left_end: left_range_end.unwrap(),
                        right_end: RangeEnd::Include { n },
                        ways: acc,
                    });
                    acc -= sub;
                    left_range_end = if acc == 0 {
                        Option::None
                    } else {
                        Option::Some(RangeEnd::Exclude { n })
                    };
                }
                REPoint::RightOf { n } => {
                    let left_range_end_unwrap = left_range_end.clone().unwrap();
                    let mb_prev_n = get_n(&left_range_end_unwrap);
                    if mb_prev_n.is_none() || mb_prev_n.unwrap() != n {
                        result.push(Range {
                            left_end: left_range_end_unwrap,
                            right_end: RangeEnd::Include { n },
                            ways: acc,
                        });
                    }
                    acc += add;
                    left_range_end = Option::Some(RangeEnd::Exclude { n });
                }
                REPoint::RightInf => {
                    result.push(Range {
                        left_end: left_range_end.clone().unwrap(),
                        right_end: RangeEnd::Open,
                        ways: acc,
                    });
                    acc -= sub;
                    left_range_end = Option::None;
                }
            }
        }
    }

    assert!(
        acc == 0,
        "acc at the end should be 0, found: {0} for ranges: [{1}]",
        acc,
        ranges
            .iter()
            .map(|r| show_range(r))
            .collect::<Vec<String>>()
            .join(", ")
    );

    result
}

fn run_code_range(ranges_start: &Vec<Range>, sts: &Vec<St>) -> Vec<Range> {
    let mut ranges = ranges_start.clone();
    for st in sts {
        let mut new_ranges = Vec::new();
        for range in ranges {
            new_ranges.extend(run_st_range(&range, st));
        }
        ranges = add_weighted_ranges(&new_ranges);
    }

    ranges
}

fn part1(code: Vec<St>) -> i64 {
    run_code(2026, &code)
}

fn part2(code: Vec<St>) -> i64 {
    let ranges = run_code_range(
        &vec![Range {
            left_end: RangeEnd::Open,
            right_end: RangeEnd::Open,
            ways: 1,
        }],
        &code,
    );
    ranges
        .iter()
        .filter(|&r| number_in_range(2026, r))
        .map(|r| r.ways)
        .sum()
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
        .map(|input_path| read_code(input_path))
        .map(|code| (part1(code.clone()), part2(code)))
        .unwrap(),
    );
}
