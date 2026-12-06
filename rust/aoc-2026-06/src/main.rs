use faer::{linalg::solvers::Solve, mat};
use std::collections::HashMap;
use std::collections::HashSet;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

use itertools::Itertools;

#[derive(Debug, Clone)]
struct Manual {
    grid: HashMap<i32, Vec<i32>>,
    depth_map: HashMap<i32, i32>,
    c1: (i32, i32),
    c2: (i32, i32),
    c3: (i32, i32),
    control: i32,
}

fn read_manual<P>(filename: P) -> Manual
where
    P: AsRef<path::Path>,
{
    let mut lines = fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(String::from)
        .collect::<Vec<String>>();

    let c1x = lines[0].parse().unwrap();
    lines.remove(0);
    let c1y = lines[0].parse().unwrap();
    lines.remove(0);
    let c2x = lines[0].parse().unwrap();
    lines.remove(0);
    let c2y = lines[0].parse().unwrap();
    lines.remove(0);
    let c3x = lines[0].parse().unwrap();
    lines.remove(0);
    let c3y = lines[0].parse().unwrap();
    lines.remove(0);
    let control = lines[0].parse().unwrap();
    lines.remove(0);

    let mut grid: HashMap<i32, Vec<i32>> = HashMap::new();
    let mut depth_map: HashMap<i32, i32> = HashMap::new();
    for cs in lines.clone() {
        let mut vals = cs.split('-');
        let x = vals.next().map(|v| v.parse().unwrap()).unwrap();
        let ys: Vec<i32> = vals
            .next()
            .map(|vs| vs.split(',').map(|v| v.parse().unwrap()).collect())
            .unwrap();

        grid.insert(
            x,
            grid.get(&x)
                .map(|vs| {
                    vec![vs.clone(), ys.clone()]
                        .concat()
                        .into_iter()
                        .unique()
                        .collect()
                })
                .unwrap_or(ys.clone()),
        );
        for y in ys.clone() {
            grid.insert(
                y,
                grid.get(&y)
                    .map(|vs| {
                        [vs.clone(), vec![x.clone()]]
                            .concat()
                            .into_iter()
                            .unique()
                            .collect()
                    })
                    .unwrap_or(vec![x]),
            );
        }
    }

    let mut layer: Vec<i32> = grid
        .iter()
        .filter(|(_, ys)| ys.len() < 4)
        .map(|(&x, _)| x)
        .collect();
    for &x in layer.iter() {
        depth_map.insert(x, 0);
    }
    let mut d = 1;
    while layer.len() > 0 {
        layer = layer
            .iter()
            .map(|x| {
                grid.get(x)
                    .unwrap()
                    .iter()
                    .filter(|&x| !depth_map.contains_key(x))
                    .map(|&x| x.clone())
                    .collect()
            })
            .concat();
        for &x in layer.iter() {
            depth_map.insert(x, d);
        }
        d += 1;
    }
    Manual {
        grid: grid,
        depth_map: depth_map,
        c1: (c1x, c1y),
        c2: (c2x, c2y),
        c3: (c3x, c3y),
        control: control,
    }
}

fn min_distances(manual: &Manual) -> HashMap<i32, i32> {
    let mut visited: HashMap<i32, i32> = HashMap::from([(manual.control.clone(), 0)]);
    let mut front: HashSet<&i32> = HashSet::from([&manual.control]);

    let mut d: i32 = 1;
    while !front.is_empty() {
        let mut front_new = HashSet::new();
        for x in front {
            for x1 in manual.grid.get(x).unwrap() {
                if !visited.contains_key(x1) {
                    front_new.insert(x1);
                }
            }
        }
        front = front_new;
        for &&x in front.iter() {
            visited.insert(x, d);
        }
        d += 1;
    }

    visited
}

fn make_circle((x, y): (i32, i32), r: i32) -> HashSet<(i32, i32)> {
    let mut ps = HashSet::new();
    for x1 in 0..=r {
        ps.insert((x + x1, y + r - x1));
        ps.insert((x - x1, y + r - x1));
        if x1 != r {
            ps.insert((x + x1, y - r + x1));
            ps.insert((x - x1, y - r + x1));
        }
    }

    ps
}

fn build_grid(manual: &Manual) -> Vec<Vec<i32>> {
    let mut grid: Vec<Vec<i32>> = vec![];
    let mut added: HashSet<i32> = HashSet::new();

    let mut corner: i32 = manual
        .grid
        .iter()
        .filter(|(_, vs)| vs.len() == 2)
        .next()
        .unwrap()
        .0
        .clone();
    let mut top_level = true;
    while added.len() < manual.grid.len() {
        let mut row_hash: HashSet<i32> = HashSet::from([corner]);
        let mut row: Vec<i32> = vec![corner];
        let mut node: i32 = corner;
        let mut done = false;
        while !done {
            node = manual
                .grid
                .get(&node)
                .map(|vs| {
                    vs.iter()
                        .filter(|&v| {
                            !row_hash.contains(v)
                                && !added.contains(v)
                                && ((top_level && manual.grid.get(v).unwrap().len() < 4)
                                    || manual
                                        .grid
                                        .get(v)
                                        .unwrap()
                                        .iter()
                                        .any(|v1| added.contains(v1)))
                        })
                        .next()
                })
                .flatten()
                .unwrap()
                .clone();
            row_hash.insert(node);
            row.push(node);
            done = manual.grid.get(&node).unwrap().len() == manual.grid.get(&corner).unwrap().len();
        }
        grid.push(row.iter().copied().collect());
        for v in row {
            added.insert(v);
        }
        top_level = false;
        if added.len() < manual.grid.len() {
            corner = manual
                .grid
                .get(&corner)
                .unwrap()
                .iter()
                .filter(|&v| !added.contains(v))
                .next()
                .unwrap()
                .clone();
        }
    }

    grid
}

fn convert(x: f64) -> i32 {
    x.round() as i32
}

fn part1(manual: Manual) -> i32 {
    manual.depth_map.into_iter().max_by_key(|&v| v.1).unwrap().0
}

// fn part2(manual: Manual) -> String {
//     let dists = min_distances(&manual);
//     let circle1 = make_circle(manual.c1, dists.get(&1).unwrap().clone());
//     let circle2 = make_circle(manual.c2, dists.get(&2).unwrap().clone());
//     let circle3 = make_circle(manual.c3, dists.get(&3).unwrap().clone());
//
//     let mut triangulated = circle1
//         .intersection(&circle2)
//         .copied()
//         .collect::<HashSet<_>>()
//         .intersection(&circle3)
//         .copied()
//         .collect::<Vec<_>>();
//     triangulated.sort();
//     println!(
//         "{0}",
//         triangulated
//             .clone()
//             .iter()
//             .map(|(x, y)| format!("({0},{1})", x, y))
//             .join(",")
//     );
//     format!("{0},{1}", triangulated[0].0, triangulated[0].1)
// }

fn part2(manual: Manual) -> String {
    let grid = build_grid(&manual);
    let grid_map: HashMap<i32, (i32, i32)> = grid
        .iter()
        .enumerate()
        .map(|(y, vs)| {
            vs.iter()
                .enumerate()
                .map(move |(x, &v)| (v, (x.try_into().unwrap(), y.try_into().unwrap())))
        })
        .flatten()
        .collect();
    let (x1, y1) = grid_map.get(&1).unwrap();
    let (x2, y2) = grid_map.get(&2).unwrap();
    let (x3, y3) = grid_map.get(&3).unwrap();

    let a = mat![
        [
            x1.clone().try_into().unwrap(),
            y1.clone().try_into().unwrap(),
            1.,
            0.,
            0.,
            0.
        ],
        [
            0.,
            0.,
            0.,
            x1.clone().try_into().unwrap(),
            y1.clone().try_into().unwrap(),
            1.
        ],
        [
            x2.clone().try_into().unwrap(),
            y2.clone().try_into().unwrap(),
            1.,
            0.,
            0.,
            0.
        ],
        [
            0.,
            0.,
            0.,
            x2.clone().try_into().unwrap(),
            y2.clone().try_into().unwrap(),
            1.
        ],
        [
            x3.clone().try_into().unwrap(),
            y3.clone().try_into().unwrap(),
            1.,
            0.,
            0.,
            0.
        ],
        [
            0.,
            0.,
            0.,
            x3.clone().try_into().unwrap(),
            y3.clone().try_into().unwrap(),
            1.
        ],
    ];
    let lu = a.partial_piv_lu();
    let r1: f64 = manual.c1.0.try_into().unwrap();
    let r2: f64 = manual.c1.1.try_into().unwrap();
    let r3: f64 = manual.c2.0.try_into().unwrap();
    let r4: f64 = manual.c2.1.try_into().unwrap();
    let r5: f64 = manual.c3.0.try_into().unwrap();
    let r6: f64 = manual.c3.1.try_into().unwrap();
    let mut rhs = mat![[r1], [r2], [r3], [r4], [r5], [r6]];
    lu.solve_in_place(&mut rhs);
    let ax = convert(rhs[(0, 0)]);
    let ay = convert(rhs[(3, 0)]);
    let bx = convert(rhs[(1, 0)]);
    let by = convert(rhs[(4, 0)]);
    let cx = convert(rhs[(2, 0)]);
    let cy = convert(rhs[(5, 0)]);

    println!("coef: x' = {0}x + {1}y + {2}", ax, bx, cx);
    println!("coef: y' = {0}x + {1}y + {2}", ay, by, cy);

    let c2026 = grid_map.get(&manual.control).unwrap();

    let ct2026x = ax * c2026.0 + bx * c2026.1 + cx;
    let ct2026y = ay * c2026.0 + by * c2026.1 + cy;

    println!("1: {0},{1}", x1, y1);
    println!("2: {0},{1}", x2, y2);
    println!("3: {0},{1}", x3, y3);
    println!("control: {0},{1}", ct2026x, ct2026y);
    format!("{0},{1}", ct2026x, ct2026y)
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
        .map(|input_path| read_manual(input_path))
        .map(|manual| (part1(manual.clone()), part2(manual)))
        .unwrap(),
    );
}
