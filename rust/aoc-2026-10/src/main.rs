use std::collections::HashMap;
use std::collections::HashSet;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

#[derive(Debug, PartialEq, Eq, Hash, Clone)]
enum Direction {
    Right,
    Left,
    Up,
    Down,
}

type Point = (usize, usize);

fn get_direction(from: Point, to: Point) -> Direction {
    if from.0 < to.0 {
        Direction::Right
    } else if from.0 > to.0 {
        Direction::Left
    } else if from.1 < to.1 {
        Direction::Down
    } else {
        Direction::Up
    }
}

fn apply_direction(d: &Direction, p: &Point) -> Point {
    match d {
        Direction::Up => (p.0, p.1 - 1),
        Direction::Left => (p.0 - 1, p.1),
        Direction::Down => (p.0, p.1 + 1),
        Direction::Right => (p.0 + 1, p.1),
    }
}

fn read_areas<P>(filename: P) -> Vec<Vec<Vec<char>>>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .split("\n\n")
        .map(|area| area.lines().map(|x| x.chars().collect()).collect())
        .collect()
}

fn find_robots(area: &Vec<Vec<char>>) -> Vec<Point> {
    let mut robots = Vec::new();

    for j in 0..area.len() {
        for i in 0..area[j].len() {
            if area[j][i] == '@' {
                robots.push((i, j));
            }
        }
    }

    robots
}

fn find_shelter(area: &Vec<Vec<char>>, p0: Point) -> Point {
    let mut visited: HashSet<Point> = HashSet::from([p0]);
    let mut front: HashSet<Point> = HashSet::from([p0]);
    let mut found: Option<Point> = Option::None;

    while !front.clone().is_empty() && !found.is_some() {
        front = front
            .iter()
            .flat_map(|(rx, ry)| {
                let x = rx.clone();
                let y = ry.clone();
                [(x - 1, y), (x + 1, y), (x, y + 1), (x, y - 1)]
            })
            .filter(|p| !visited.contains(p) && area[p.1][p.0] != '#')
            .collect();
        for p in front.clone().into_iter() {
            visited.insert(p);
        }
        found = front
            .clone()
            .into_iter()
            .filter(|(x, y)| area[y.clone()][x.clone()] == 'S')
            .map(|x| x.clone())
            .nth(0);
    }

    found.unwrap()
}

fn shortest_dist_to(area: &Vec<Vec<char>>, p: &Point, target: char) -> Vec<Direction> {
    let mut front: Vec<Point> = vec![*p];
    let mut visited: HashMap<Point, usize> = HashMap::from([(p.clone(), 0)]);

    let mut current_dist: usize = 1;

    while front
        .clone()
        .into_iter()
        .map(|(i, j)| area[j][i])
        .filter(|&c| c == target)
        .count()
        == 0
    {
        front = front
            .clone()
            .into_iter()
            .flat_map(|(x, y)| {
                [(x - 1, y), (x + 1, y), (x, y + 1), (x, y - 1)]
                    .into_iter()
                    .filter(|&(i, j)| area[j][i] != '#' && !visited.contains_key(&(i, j)))
            })
            .collect();
        for p in front.clone() {
            visited.insert(p, current_dist);
        }
        current_dist += 1;
    }

    let mut cur_coord = front
        .clone()
        .into_iter()
        .map(|(i, j)| ((i, j), area[j][i]))
        .filter(|&(_p, c)| c == target)
        .nth(0)
        .unwrap()
        .0;
    let mut path: Vec<Point> = vec![cur_coord];

    while cur_coord != *p {
        cur_coord = [
            (cur_coord.0 - 1, cur_coord.1),
            (cur_coord.0 + 1, cur_coord.1),
            (cur_coord.0, cur_coord.1 - 1),
            (cur_coord.0, cur_coord.1 + 1),
        ]
        .iter()
        .filter(|p1| {
            visited.get(p1).is_some()
                && visited.get(p1).unwrap().clone() == visited.get(&cur_coord).unwrap() - 1
        })
        .nth(0)
        .unwrap()
        .clone();
        path.push(cur_coord);
    }

    if path.len() == 0 {
        return Vec::new();
    }

    path.reverse();

    path.clone()
        .into_iter()
        .zip(path.into_iter().skip(1))
        .map(|(p_from, p_to)| get_direction(p_from, p_to))
        .collect()
}

fn broadcast_shortest_dist_to(
    area: &Vec<Vec<char>>,
    robot_shelters_sets: &HashSet<(Vec<(Point, Point)>, Vec<Direction>)>,
    previous_locations: &mut HashSet<Vec<(Point, Point)>>,
    depth: i32,
) -> Option<Vec<Direction>> {
    let ends: Vec<(Vec<(Point, Point)>, Vec<Direction>)> = robot_shelters_sets
        .into_iter()
        .filter(|&(robot_shelters, _ds)| robot_shelters.into_iter().all(|(pr, ps)| pr == ps))
        .map(|x| x.clone())
        .collect();
    if ends.len() > 0 {
        println!(
            "success: {0}, {1}, {2:?}",
            ends[0].1.len(),
            previous_locations.len(),
            ends[0].1
        );
        return Option::Some(ends[0].1.clone());
    }
    println!(
        "still there: {0}, {1}, {2}",
        depth,
        previous_locations.len(),
        robot_shelters_sets.len()
    );

    let mut new_robot_shelters_sets: HashSet<(Vec<(Point, Point)>, Vec<Direction>)> =
        HashSet::new();
    for d in [
        Direction::Right,
        Direction::Left,
        Direction::Up,
        Direction::Down,
    ] {
        let new_robots_shelters_sets_for_direction: HashSet<(Vec<(Point, Point)>, Vec<Direction>)> =
            robot_shelters_sets
                .into_iter()
                .map(|(robot_shelters, ds)| {
                    let mut new_ds = ds.clone();
                    new_ds.push(d.clone());
                    (
                        robot_shelters
                            .into_iter()
                            .map(|(r, s)| {
                                let new_r = apply_direction(&d, &r);
                                if area[new_r.1][new_r.0] == '#' {
                                    (*r, *s)
                                } else {
                                    (new_r, *s)
                                }
                            })
                            .collect::<Vec<(Point, Point)>>(),
                        new_ds,
                    )
                })
                .filter(|(robot_shelters, ds)| {
                    if !previous_locations.contains(robot_shelters)
                        && (ds.len() < 2
                            || !vec![
                                vec![Direction::Up, Direction::Down],
                                vec![Direction::Down, Direction::Up],
                                vec![Direction::Right, Direction::Left],
                                vec![Direction::Left, Direction::Right],
                            ]
                            .contains(
                                &ds.iter()
                                    .skip(ds.len() - 2)
                                    .map(|x| x.clone())
                                    .collect::<Vec<Direction>>(),
                            ))
                    {
                        previous_locations.insert(robot_shelters.clone());
                        true
                    } else {
                        false
                    }
                })
                .collect();
        new_robot_shelters_sets.extend(new_robots_shelters_sets_for_direction);
    }
    broadcast_shortest_dist_to(
        area,
        &new_robot_shelters_sets,
        previous_locations,
        depth + 1,
    )
}

fn part1(areas: &Vec<Vec<Vec<char>>>) -> usize {
    areas
        .iter()
        .map(|area| {
            find_robots(area)
                .into_iter()
                .map(|r| shortest_dist_to(area, &r, 'S').len())
                .sum::<usize>()
        })
        .product()
}

fn part2(areas: &Vec<Vec<Vec<char>>>) -> usize {
    areas
        .iter()
        .map(|area| {
            broadcast_shortest_dist_to(
                area,
                &HashSet::from([(
                    find_robots(area)
                        .into_iter()
                        .map(|r| {
                            let shelter = find_shelter(area, r);
                            (r, shelter)
                        })
                        .collect(),
                    Vec::new(),
                )]),
                &mut HashSet::new(),
                0,
            )
            .unwrap()
            .len()
        })
        .product()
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
        .map(|input_path| read_areas(input_path))
        .map(|areas| (part1(&areas.clone()), part2(&areas)))
        .unwrap(),
    );
}
