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

fn parse_lines(lines: Vec<String>) -> Result<(Vec<(i64, i64)>, Vec<i64>), String> {
    match lines.split(|x| x == "").collect::<Vec<&[String]>>()[..] {
        [rs, is] => match (parse_ranges(rs), parse_ingredients(is)) {
            (Result::Ok(ranges), Result::Ok(ingredients)) => {
                Result::Ok((optimize_ranges(ranges), ingredients))
            }
            (Result::Ok(_), Result::Err(err)) => {
                Result::Err(format!("Error while parsing ingredients: {err}"))
            }
            (Result::Err(err), Result::Ok(_)) => {
                Result::Err(format!("Error while parsing ranges: {err}"))
            }
            _ => Result::Err(String::from("Something is very wrong while parsing lines")),
        },
        _ => Result::Err(String::from(
            "Can't parse lines: cant divide ranges and ingredients",
        )),
    }
}

fn parse_ranges(lines: &[String]) -> Result<Vec<(i64, i64)>, String> {
    lines.iter().map(parse_range).collect()
}

fn parse_range(line: &String) -> Result<(i64, i64), String> {
    match line.split(|x| x == '-').collect::<Vec<&str>>()[..] {
        [x, y] => match (
            parse_integer(&String::from(x)),
            parse_integer(&String::from(y)),
        ) {
            (Result::Ok(i), Result::Ok(j)) => Result::Ok((i, j)),
            (Result::Ok(_), Result::Err(err)) => {
                Result::Err(format!("Wrong second number in {line}: err {err}"))
            }
            (Result::Err(err), Result::Ok(_)) => {
                Result::Err(format!("Wrong first number in {line}: err {err}"))
            }
            _ => Result::Err(format!(
                "Something is very wrong while parsing range {line}"
            )),
        },
        _ => Result::Err(format!("Can't parse range {line}")),
    }
}

fn parse_ingredients(lines: &[String]) -> Result<Vec<i64>, String> {
    lines.iter().map(parse_integer).collect()
}

fn parse_integer(line: &String) -> Result<i64, String> {
    match line.parse() {
        Ok(n) => Result::Ok(n),
        Err(err) => Result::Err(err.to_string()),
    }
}

fn optimize_ranges(ranges: Vec<(i64, i64)>) -> Vec<(i64, i64)> {
    if ranges.is_empty() {
        return ranges;
    }
    let mut ranges_optimized = ranges.clone();
    ranges_optimized.sort_by_key(|i| i.0);
    let mut index = 1;
    while index < ranges_optimized.len() {
        if ranges_optimized[index - 1].1 >= ranges_optimized[index].0 {
            if ranges_optimized[index].1 > ranges_optimized[index - 1].1 {
                ranges_optimized[index - 1].1 = ranges_optimized[index].1;
            }
            ranges_optimized.remove(index);
        } else {
            index += 1;
        }
    }
    return ranges_optimized;
}

fn part1(ranges: Vec<(i64, i64)>, ingredients: Vec<i64>) -> i64 {
    ingredients.iter().fold(0, |acc, i| {
        match ranges.iter().any(|(j, k)| i >= j && i <= k) {
            true => acc + 1,
            _ => acc,
        }
    })
}

fn part2(ranges: Vec<(i64, i64)>) -> i64 {
    ranges.iter().map(|(i, j)| j - i + 1).sum()
}

fn main() {
    let input_rel_path = env::args()
        .nth(1)
        .unwrap_or_else(|| String::from("./input"));

    let result = match path::absolute(input_rel_path).and_then(|input_path| {
        read_lines(input_path).map(|lines| lines.map_while(io::Result::ok).collect())
    }) {
        io::Result::Ok(x) => Result::Ok(x),
        io::Result::Err(err) => Result::Err(err.to_string()),
    }
    .and_then(parse_lines)
    .map(|(ranges, ingredients)| (part1(ranges.clone(), ingredients), part2(ranges)));

    match result {
        Result::Ok((x, y)) => println!("{x} - {y}"),
        Result::Err(err) => println!("something is wrong!\n{err}"),
    }
}
