use core::fmt;
use nom::{
    branch::alt,
    bytes::complete::tag,
    character::complete::i64,
    combinator::map,
    sequence::{pair, preceded, terminated},
    IResult, Parser,
};
use std::{collections::HashMap, path};
use std::{collections::HashSet, env};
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

fn run_op_int_rev(acc: i64, op: &OpInt) -> i64 {
    match op {
        OpInt::Add { n } => acc - n,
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

fn run_st_rev(accs: &HashSet<i64>, st: &St) -> HashSet<i64> {
    match st {
        St::Let { op } => accs
            .into_iter()
            .map(|&acc| run_op_int_rev(acc, op))
            .collect(),
        St::If { op_cond, op_let } => {
            let mut accs_new: HashSet<i64> = HashSet::new();
            for acc in accs {
                if !run_op_bool(*acc, op_cond) {
                    accs_new.insert(*acc);
                }
                let possible_prev_acc = run_op_int_rev(*acc, op_let);
                if run_op_bool(possible_prev_acc, op_cond) {
                    accs_new.insert(possible_prev_acc);
                }
            }
            accs_new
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

fn run_code_rev(accs_start: HashSet<i64>, sts: &Vec<St>) -> HashSet<i64> {
    let mut accs = accs_start.clone();
    for st in sts.iter().rev() {
        accs = run_st_rev(&accs, st);
        println!("after {0:?} there are {1} starts", st, accs.len());
    }
    accs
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

fn merge_op_int(op1: &OpInt, op2: &OpInt) -> OpInt {
    match (op1, op2) {
        (OpInt::Add { n: n_prev }, OpInt::Add { n }) => OpInt::Add { n: n_prev + n },
        (OpInt::Add { n: n_prev }, OpInt::Sub { n }) => OpInt::Sub { n: n - n_prev },
        (OpInt::Sub { n: n_prev }, OpInt::Add { n }) => OpInt::Sub { n: n_prev + n },
        (OpInt::Sub { n: n_prev }, OpInt::Sub { n }) => OpInt::Add { n: n - n_prev },
    }
}

fn optimize_code(code_init: &Vec<St>) -> Vec<St> {
    let mut code = code_init.clone();
    let mut optimized_code: Vec<St> = Vec::new();
    let mut last_op: St = code.remove(0);

    for st in code {
        match (last_op.clone(), st.clone()) {
            (St::Let { op: op_prev }, St::Let { op }) => {
                last_op = St::Let {
                    op: merge_op_int(&op_prev, &op),
                };
            }
            _ => {
                optimized_code.push(last_op);
                last_op = st.clone();
            }
        }
    }
    optimized_code.push(last_op);

    optimized_code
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

fn get_is_include(re: &RangeEnd) -> bool {
    match re {
        RangeEnd::Open => false,
        RangeEnd::Include { n: _n } => true,
        RangeEnd::Exclude { n: _n } => false,
    }
}
fn are_not_overlaping(range1: &Range, range2: &Range) -> bool {
    match (
        &range1.left_end,
        &range1.right_end,
        &range2.left_end,
        &range2.right_end,
    ) {
        (RangeEnd::Open, RangeEnd::Open, _, _) | (_, _, RangeEnd::Open, RangeEnd::Open) => false,
        (RangeEnd::Open, RangeEnd::Include { n: n1 }, RangeEnd::Include { n: n2 }, _)
        | (RangeEnd::Include { n: n2 }, _, RangeEnd::Open, RangeEnd::Include { n: n1 })
        | (RangeEnd::Include { n: n2 }, RangeEnd::Open, _, RangeEnd::Include { n: n1 })
        | (_, RangeEnd::Include { n: n1 }, RangeEnd::Include { n: n2 }, RangeEnd::Open) => n2 > n1,
        (RangeEnd::Open, RangeEnd::Include { n: n1 }, RangeEnd::Exclude { n: n2 }, _)
        | (RangeEnd::Open, RangeEnd::Exclude { n: n1 }, RangeEnd::Include { n: n2 }, _)
        | (RangeEnd::Open, RangeEnd::Exclude { n: n1 }, RangeEnd::Exclude { n: n2 }, _)
        | (RangeEnd::Include { n: n2 }, _, RangeEnd::Open, RangeEnd::Exclude { n: n1 })
        | (RangeEnd::Exclude { n: n2 }, _, RangeEnd::Open, RangeEnd::Include { n: n1 })
        | (RangeEnd::Exclude { n: n2 }, _, RangeEnd::Open, RangeEnd::Exclude { n: n1 })
        | (RangeEnd::Include { n: n2 }, RangeEnd::Open, _, RangeEnd::Exclude { n: n1 })
        | (RangeEnd::Exclude { n: n2 }, RangeEnd::Open, _, RangeEnd::Include { n: n1 })
        | (RangeEnd::Exclude { n: n2 }, RangeEnd::Open, _, RangeEnd::Exclude { n: n1 })
        | (_, RangeEnd::Include { n: n1 }, RangeEnd::Exclude { n: n2 }, RangeEnd::Open)
        | (_, RangeEnd::Exclude { n: n1 }, RangeEnd::Include { n: n2 }, RangeEnd::Open)
        | (_, RangeEnd::Exclude { n: n1 }, RangeEnd::Exclude { n: n2 }, RangeEnd::Open) => n2 >= n1,
        (RangeEnd::Open, _, RangeEnd::Open, _) | (_, RangeEnd::Open, _, RangeEnd::Open) => false,
        _ => {
            let n11 = get_n(&range1.left_end).unwrap();
            let n12 = get_n(&range1.right_end).unwrap();
            let n21 = get_n(&range2.left_end).unwrap();
            let n22 = get_n(&range2.right_end).unwrap();
            let is_strict1 = get_is_include(&range1.right_end) && get_is_include(&range2.left_end);
            let is_strict2 = get_is_include(&range2.right_end) && get_is_include(&range1.left_end);
            is_strict1 && n12 < n21 && n12 < n22
                || !is_strict1 && n12 <= n21 && n12 <= n22
                || is_strict2 && n22 < n11 && n22 < n12
                || !is_strict2 && n22 <= n11 && n22 <= n12
        }
    }
}

fn invert_range_end(re: &RangeEnd) -> RangeEnd {
    match re {
        RangeEnd::Open => RangeEnd::Open,
        RangeEnd::Include { n } => RangeEnd::Exclude { n: n.clone() },
        RangeEnd::Exclude { n } => RangeEnd::Include { n: n.clone() },
    }
}

fn get_overlaps(range1: &Range, range2: &Range) -> Vec<Range> {
    match (
        &range1.left_end,
        &range1.right_end,
        &range2.left_end,
        &range2.right_end,
    ) {
        (RangeEnd::Open, RangeEnd::Open, RangeEnd::Open, RangeEnd::Open) => vec![Range {
            left_end: RangeEnd::Open,
            right_end: RangeEnd::Open,
            ways: range1.ways + range2.ways,
        }],
        (RangeEnd::Open, RangeEnd::Open, _, RangeEnd::Open) => vec![
            Range {
                left_end: RangeEnd::Open,
                right_end: invert_range_end(&range2.left_end),
                ways: range1.ways,
            },
            Range {
                left_end: range2.left_end.clone(),
                right_end: RangeEnd::Open,
                ways: range1.ways + range1.ways + range2.ways,
            },
        ],
        (RangeEnd::Open, RangeEnd::Open, RangeEnd::Open, _) => vec![
            Range {
                left_end: RangeEnd::Open,
                right_end: range2.right_end.clone(),
                ways: range1.ways + range2.ways,
            },
            Range {
                left_end: invert_range_end(&range2.right_end),
                right_end: RangeEnd::Open,
                ways: range1.ways + range1.ways,
            },
        ],
        (_, RangeEnd::Open, RangeEnd::Open, RangeEnd::Open) => get_overlaps(range2, range1),
        (RangeEnd::Open, _, RangeEnd::Open, RangeEnd::Open) => get_overlaps(range2, range1),
        // both opened from the left
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n1 },
            RangeEnd::Open,
            RangeEnd::Include { n: n2 },
        )
        | (
            RangeEnd::Open,
            RangeEnd::Exclude { n: n1 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n2 },
        ) => {
            if n1 == n2 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range1.clone()
                }]
            } else if n1 < n2 {
                vec![
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        ways: range2.ways,
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                    },
                ]
            } else {
                get_overlaps(range2, range1)
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n1 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n2 },
        ) => {
            if n1 == n2 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n1 < n2 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end.clone()),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Open,
            RangeEnd::Include { n: _n2 },
        ) => get_overlaps(range2, range1),
        // both opened from the right
        (
            RangeEnd::Include { n: n1 },
            RangeEnd::Open,
            RangeEnd::Include { n: n2 },
            RangeEnd::Open,
        )
        | (
            RangeEnd::Exclude { n: n1 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n2 },
            RangeEnd::Open,
        ) => {
            if n1 == n2 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range1.clone()
                }]
            } else if n2 < n1 {
                vec![
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        ways: range2.ways,
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                    },
                ]
            } else {
                get_overlaps(range2, range1)
            }
        }
        (
            RangeEnd::Include { n: n1 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n2 },
            RangeEnd::Open,
        ) => {
            if n1 == n2 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: RangeEnd::Open,
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range1.left_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n2 < n1 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: RangeEnd::Open,
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end.clone()),
                        ways: range2.ways,
                    },
                ]
            } else {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: RangeEnd::Open,
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                ]
            }
        }
        (
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Open,
            RangeEnd::Include { n: _n2 },
            RangeEnd::Open,
        ) => get_overlaps(range2, range1),
        // opened from diferent sides
        (
            RangeEnd::Include { n: n1 },
            RangeEnd::Open,
            RangeEnd::Open,
            RangeEnd::Include { n: n2 },
        ) => {
            if n1 == n2 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.right_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.left_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            }
        }
        (
            RangeEnd::Include { n: _n1 },
            RangeEnd::Open,
            RangeEnd::Open,
            RangeEnd::Exclude { n: _n2 },
        )
        | (
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Open,
            RangeEnd::Open,
            RangeEnd::Include { n: _n2 },
        )
        | (
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Open,
            RangeEnd::Open,
            RangeEnd::Exclude { n: _n2 },
        ) => {
            vec![
                Range {
                    left_end: RangeEnd::Open,
                    right_end: invert_range_end(&range1.left_end),
                    ways: range2.ways,
                },
                Range {
                    left_end: range1.left_end.clone(),
                    right_end: range2.right_end.clone(),
                    ways: range1.ways + range2.ways,
                },
                Range {
                    left_end: invert_range_end(&range2.right_end),
                    right_end: RangeEnd::Open,
                    ways: range1.ways,
                },
            ]
        }
        (
            RangeEnd::Open,
            RangeEnd::Include { n: _n1 },
            RangeEnd::Include { n: _n2 },
            RangeEnd::Open,
        )
        | (
            RangeEnd::Open,
            RangeEnd::Include { n: _n1 },
            RangeEnd::Exclude { n: _n2 },
            RangeEnd::Open,
        )
        | (
            RangeEnd::Open,
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Include { n: _n2 },
            RangeEnd::Open,
        )
        | (
            RangeEnd::Open,
            RangeEnd::Exclude { n: _n1 },
            RangeEnd::Exclude { n: _n2 },
            RangeEnd::Open,
        ) => get_overlaps(range2, range1),
        // one open from left
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n21 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range1.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        right_end: range2.left_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.left_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 11");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n21 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range1.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        right_end: range2.left_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.left_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 12");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 13");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 14");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range2.right_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 15");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 16");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range2.right_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 17");
            }
        }
        (
            RangeEnd::Open,
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 < n12 && n22 < n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n12 && n22 == n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n21 < n12 && n22 > n12 {
                vec![
                    Range {
                        left_end: RangeEnd::Open,
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else {
                panic!("no way 18");
            }
        }
        // one open from right
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Open,
            RangeEnd::Include { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 >= n11 {
                vec![
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n22 == n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range2.right_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.left_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 19");
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Open,
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 20");
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range1.left_end.clone(),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n22 == n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range2.right_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.left_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 21");
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range1.left_end.clone(),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 22");
            }
        }
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Open,
            RangeEnd::Include { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.left_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 23");
            }
        }
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Open,
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.left_end.clone(),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 24");
            }
        }
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 25");
            }
        }
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Open,
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n21 > n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 == n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else if n21 < n11 && n22 > n11 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: RangeEnd::Open,
                        ways: range1.ways,
                    },
                ]
            } else {
                panic!("no way 26");
            }
        }
        // both closed
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range1.clone()
                }]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                ]
            } else {
                panic!("no way 1")
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else {
                panic!("no way 2")
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else {
                panic!("no way 3")
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else {
                panic!("no way 4");
            }
        }
        (
            RangeEnd::Include { n: _n11 },
            RangeEnd::Exclude { n: _n12 },
            RangeEnd::Include { n: _n21 },
            RangeEnd::Include { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Include { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range2.clone()
                }]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else {
                panic!("no way 5")
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: range2.right_end.clone(),
                        ..range2.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range2.right_end.clone(),
                        ..range2.clone()
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range2.right_end.clone(),
                        ..range2.clone()
                    },
                ]
            } else {
                panic!("no way 6")
            }
        }
        (
            RangeEnd::Include { n: n11 },
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        right_end: range1.left_end.clone(),
                        ..range1.clone()
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else {
                panic!("no way 7")
            }
        }
        (
            RangeEnd::Exclude { n: _n11 },
            RangeEnd::Include { n: _n12 },
            RangeEnd::Include { n: _n21 },
            RangeEnd::Include { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Exclude { n: _n11 },
            RangeEnd::Include { n: _n12 },
            RangeEnd::Include { n: _n21 },
            RangeEnd::Exclude { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Include { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range2.clone()
                }]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else {
                panic!("no way 8")
            }
        }
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Include { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: range1.right_end.clone(),
                        ..range1.clone()
                    },
                ]
            } else {
                panic!("no way 9");
            }
        }
        (
            RangeEnd::Exclude { n: _n11 },
            RangeEnd::Exclude { n: _n12 },
            RangeEnd::Include { n: _n21 },
            RangeEnd::Include { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Exclude { n: _n11 },
            RangeEnd::Exclude { n: _n12 },
            RangeEnd::Include { n: _n21 },
            RangeEnd::Exclude { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Exclude { n: _n11 },
            RangeEnd::Exclude { n: _n12 },
            RangeEnd::Exclude { n: _n21 },
            RangeEnd::Include { n: _n22 },
        ) => get_overlaps(range2, range1),
        (
            RangeEnd::Exclude { n: n11 },
            RangeEnd::Exclude { n: n12 },
            RangeEnd::Exclude { n: n21 },
            RangeEnd::Exclude { n: n22 },
        ) => {
            if n11 == n21 && n12 == n22 {
                vec![Range {
                    ways: range1.ways + range2.ways,
                    ..range2.clone()
                }]
            } else if n11 == n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 == n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 < n21 && n12 > n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range2.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range2.right_end),
                        right_end: range1.right_end.clone(),
                        ways: range1.ways,
                    },
                ]
            } else if n11 > n21 && n12 < n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        ways: range1.ways + range2.ways,
                        ..range1.clone()
                    },
                    Range {
                        left_end: invert_range_end(&range1.right_end),
                        right_end: range2.right_end.clone(),
                        ways: range2.ways,
                    },
                ]
            } else if n11 > n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: invert_range_end(&range1.left_end),
                        ways: range2.ways,
                    },
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else if n11 < n21 && n12 == n22 {
                vec![
                    Range {
                        left_end: range1.left_end.clone(),
                        right_end: invert_range_end(&range2.left_end),
                        ways: range1.ways,
                    },
                    Range {
                        left_end: range2.left_end.clone(),
                        right_end: range2.right_end.clone(),
                        ways: range1.ways + range2.ways,
                    },
                ]
            } else {
                panic!("no way 10")
            }
        }
        _ => get_overlaps(range2, range1),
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
    println!("point: {0:?}", points);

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

fn reconcile_ranges(ranges_start: &Vec<Range>) -> Vec<Range> {
    let mut ranges: Vec<Range> = ranges_start.clone();
    let mut result_ranges: Vec<Range> = Vec::new();
    while !ranges.is_empty() {
        let range1 = ranges.pop().unwrap();
        let mut fixed: bool = false;
        for i in 0..ranges.len() {
            let range2 = ranges[i].clone();
            if !are_not_overlaping(&range1, &range2) {
                let fixed_ranges = get_overlaps(&range1, &range2);
                // println!(
                //     "overlaps for {0} and {1}: [{2}]",
                //     show_range(&range1),
                //     show_range(&range2),
                //     fixed_ranges
                //         .iter()
                //         .map(|r| show_range(r))
                //         .collect::<Vec<String>>()
                //         .join(", "),
                // );
                ranges.remove(i);
                ranges.extend(fixed_ranges);
                fixed = true;
                break;
            }
        }
        if !fixed {
            result_ranges.push(range1);
        }
    }
    result_ranges
}

fn run_code_range(ranges_start: &Vec<Range>, sts: &Vec<St>) -> Vec<Range> {
    let mut ranges = ranges_start.clone();
    for st in sts {
        let mut new_ranges = Vec::new();
        for range in ranges {
            new_ranges.extend(run_st_range(&range, st));
        }
        println!(
            "raw ranges after {0:?} are: [{1}] (len is {2})",
            st,
            new_ranges
                .iter()
                .map(|r| show_range(r))
                .collect::<Vec<String>>()
                .join(", "),
            new_ranges.len()
        );
        ranges = reconcile_ranges(&new_ranges);
        ranges = add_weighted_ranges(&new_ranges);
        println!(
            "reconciled ranges after {0:?} are: [{1}] (len is {2})",
            st,
            ranges
                .iter()
                .map(|r| show_range(r))
                .collect::<Vec<String>>()
                .join(", "),
            ranges.len()
        );
    }

    ranges
}

fn part1(code: Vec<St>) -> i64 {
    run_code(2026, &code)
}

fn part2(code: Vec<St>) -> i64 {
    let n = 2026;
    // let optimized_code = optimize_code(&code);
    // println!("Optimized code: {0:?}", optimized_code);
    // let accs = run_code_rev(HashSet::from([n]), &code);
    // println!("{0} ways\n\n\n", accs.len());
    // println!("{0} ways: {1:?}\n\n\n", accs.len(), accs);
    // accs.len() as i64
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
        .filter(|&r| number_in_range(n, r))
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
