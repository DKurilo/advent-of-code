use std::collections::HashMap;
use std::collections::HashSet;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

#[derive(Hash, Debug, Clone, PartialEq, Eq)]
struct Point {
    x: i64,
    y: i64,
}

type Weight = i64;

#[derive(Debug, Clone)]
struct Block {
    width: i64,
    height: i64,
    nodes: Vec<Point>,
    edges: HashMap<Point, Vec<(Point, Weight)>>,
}

#[derive(Debug, Clone)]
struct Room {
    name: char,
    pattern: Vec<Vec<char>>,
    mundane: Block,
}

fn room_mundane_to_block(room: &Vec<Vec<char>>) -> Block {
    let mut nodes: HashSet<Point> = HashSet::new();
    let mut edges: HashMap<Point, Vec<(Point, Weight)>> = HashMap::new();
    for j in 0..room.len() {
        for i in 0..room[j].len() {
            let p = Point {
                x: i as i64,
                y: j as i64,
            };
            let c = room[j][i];
            if c == '.' {
                let p_up = Point { x: p.x, y: p.y - 1 };
                let p_down = Point { x: p.x, y: p.y + 1 };
                let p_left = Point { x: p.x - 1, y: p.y };
                let p_right = Point { x: p.x + 1, y: p.y };
                let can_go_up = p_up.y < 0 || room[p_up.y as usize][p_up.x as usize] == '.';
                let can_go_down = p_down.y == room.len() as i64
                    || room[p_down.y as usize][p_down.x as usize] == '.';
                let can_go_left = p_left.x < 0 || room[p_left.y as usize][p_left.x as usize] == '.';
                let can_go_right = p_right.x == room[0].len() as i64
                    || room[p_right.y as usize][p_right.x as usize] == '.';

                let new_p_up = Point {
                    x: p.x * 2 + 1,
                    y: p.y * 2,
                };
                let new_p_down = Point {
                    x: p.x * 2 + 1,
                    y: p.y * 2 + 2,
                };
                let new_p_left = Point {
                    x: p.x * 2,
                    y: p.y * 2 + 1,
                };
                let new_p_right = Point {
                    x: p.x * 2 + 2,
                    y: p.y * 2 + 1,
                };
                if can_go_up {
                    nodes.insert(new_p_up.clone());
                    if can_go_down {
                        let pw = (new_p_down.clone(), 1);
                        edges
                            .entry(new_p_up.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_left {
                        let pw = (new_p_left.clone(), 1);
                        edges
                            .entry(new_p_up.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_right {
                        let pw = (new_p_right.clone(), 1);
                        edges
                            .entry(new_p_up.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                }
                if can_go_down {
                    nodes.insert(new_p_down.clone());
                    if can_go_up {
                        let pw = (new_p_up.clone(), 1);
                        edges
                            .entry(new_p_down.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_left {
                        let pw = (new_p_left.clone(), 1);
                        edges
                            .entry(new_p_down.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_right {
                        let pw = (new_p_right.clone(), 1);
                        edges
                            .entry(new_p_down.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                }
                if can_go_left {
                    nodes.insert(new_p_left.clone());
                    if can_go_up {
                        let pw = (new_p_up.clone(), 1);
                        edges
                            .entry(new_p_left.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_down {
                        let pw = (new_p_down.clone(), 1);
                        edges
                            .entry(new_p_left.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_right {
                        let pw = (new_p_right.clone(), 1);
                        edges
                            .entry(new_p_left.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                }
                if can_go_right {
                    nodes.insert(new_p_right.clone());
                    if can_go_up {
                        let pw = (new_p_up.clone(), 1);
                        edges
                            .entry(new_p_right.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_down {
                        let pw = (new_p_down.clone(), 1);
                        edges
                            .entry(new_p_right.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                    if can_go_left {
                        let pw = (new_p_left.clone(), 1);
                        edges
                            .entry(new_p_right.clone())
                            .and_modify(|pws| {
                                pws.push(pw.clone());
                            })
                            .or_insert(vec![pw]);
                    }
                }
            }
        }
    }

    Block {
        width: (room[1].len() as i64) * 2 + 1,
        height: (room.len() as i64) * 2 + 1,
        nodes: nodes.into_iter().collect(),
        edges,
    }
}

fn read_schematic<P>(filename: P) -> Vec<Room>
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .split("\n\n\n")
        .map(|room_string| {
            let mut room_parts = room_string.split("\n\n");
            let name = room_parts
                .next()
                .unwrap()
                .split("\"")
                .nth(1)
                .unwrap()
                .chars()
                .nth(0)
                .unwrap();
            let pattern: Vec<Vec<char>> = room_parts
                .next()
                .unwrap()
                .lines()
                .map(|cs| cs.chars().collect())
                .collect();
            let mundane = room_mundane_to_block(
                &room_parts
                    .next()
                    .unwrap()
                    .lines()
                    .map(|cs| cs.chars().collect::<Vec<char>>())
                    .collect(),
            );
            Room {
                name,
                pattern,
                mundane,
            }
        })
        .collect()
}

fn simplify_block(block: &Block) -> Block {
    let enters: HashSet<Point> = block
        .nodes
        .clone()
        .into_iter()
        .filter(|n| n.x == 0 || n.y == 0 || n.x == block.width - 1 || n.y == block.height - 1)
        .collect();
    let mut working_enters: HashSet<Point> = HashSet::new();
    let mut new_edges: HashMap<Point, Vec<(Point, Weight)>> = HashMap::new();

    for n in enters.clone() {
        let mut front: HashMap<Point, Weight> = HashMap::from([(n.clone(), 0)]);
        let mut visited: HashMap<Point, Weight> = HashMap::from([(n.clone(), 0)]);

        while !front.is_empty() {
            let mut new_front: HashMap<Point, Weight> = HashMap::new();
            for (nf, w0) in front.clone() {
                let mb_pws = block.edges.get(&nf);
                if mb_pws.is_none() {
                    break;
                }
                let pws = mb_pws.unwrap();
                for pw in pws {
                    if (!visited.contains_key(&pw.0) || w0 + pw.1 < *visited.get(&pw.0).unwrap())
                        && (!new_front.contains_key(&pw.0)
                            || w0 + pw.1 < *new_front.get(&pw.0).unwrap())
                    {
                        new_front.insert(pw.0.clone(), pw.1 + w0);
                    }
                }
            }
            visited.extend(new_front.clone());
            front = new_front;
        }

        let mut pws: Vec<(Point, Weight)> = Vec::new();
        for v in visited {
            if v.0 != n && enters.contains(&v.0) {
                pws.push(v.clone());
            }
        }
        if pws.len() > 0 {
            working_enters.insert(n.clone());
            new_edges.insert(n, pws);
        }
    }

    Block {
        nodes: working_enters.into_iter().collect(),
        edges: new_edges,
        width: block.width,
        height: block.height,
    }
}

fn simplify_rooms(rooms: &Vec<Room>) -> Vec<Room> {
    rooms
        .iter()
        .map(|r| Room {
            mundane: simplify_block(&r.mundane),
            ..r.clone()
        })
        .collect()
}

fn shift_block(b: &Block, p: Point) -> Block {
    let new_nodes: Vec<Point> = b
        .clone()
        .nodes
        .iter()
        .map(|n| Point {
            x: n.x + p.x,
            y: n.y + p.y,
        })
        .collect();
    let new_edges: HashMap<Point, Vec<(Point, Weight)>> = b
        .clone()
        .edges
        .into_iter()
        .map(|(n_from, es)| {
            (
                Point {
                    x: n_from.x + p.x,
                    y: n_from.y + p.y,
                },
                es.clone()
                    .iter()
                    .map(|(p_to, w)| {
                        (
                            Point {
                                x: p_to.x + p.x,
                                y: p_to.y + p.y,
                            },
                            w.clone(),
                        )
                    })
                    .collect(),
            )
        })
        .collect();

    Block {
        nodes: new_nodes,
        edges: new_edges,
        ..b.clone()
    }
}

fn recursive_expansion(rooms: &Vec<Room>) -> Vec<Room> {
    let blocks: HashMap<char, Block> = rooms.iter().map(|r| (r.name, r.mundane.clone())).collect();
    rooms
        .clone()
        .iter()
        .map(|r| {
            let new_width = (r.mundane.width - 1) * (r.pattern[0].len() as i64) + 1;
            let new_height = (r.mundane.height - 1) * (r.pattern.len() as i64) + 1;
            let mut new_nodes: HashSet<Point> = HashSet::new();
            let mut new_edges: HashMap<Point, Vec<(Point, Weight)>> = HashMap::new();

            for i in 0..r.pattern[0].len() {
                for j in 0..r.pattern.len() {
                    let block = shift_block(
                        &blocks.get(&r.pattern[j][i]).unwrap(),
                        Point {
                            x: (i as i64) * (r.mundane.width - 1),
                            y: (j as i64) * (r.mundane.height - 1),
                        },
                    );
                    new_nodes.extend(block.nodes);
                    for e in block.edges {
                        new_edges
                            .entry(e.0)
                            .and_modify(|pws| {
                                pws.extend(e.1.clone());
                            })
                            .or_insert(e.1);
                    }
                }
            }

            Room {
                mundane: Block {
                    width: new_width,
                    height: new_height,
                    nodes: new_nodes.into_iter().collect(),
                    edges: new_edges,
                },
                ..r.clone()
            }
        })
        .collect()
}

fn part1(rooms: Vec<Room>) -> i64 {
    let mut new_rooms = rooms.clone();
    let main_room = 'T';
    let expansions = 9;
    for i in 0..expansions + 1 {
        new_rooms = simplify_rooms(&new_rooms);
        if i == expansions {
            break;
        }
        new_rooms = recursive_expansion(&new_rooms);
    }

    let final_mundane = new_rooms
        .iter()
        .filter(|r| r.name == main_room)
        .next()
        .unwrap()
        .clone()
        .mundane;
    final_mundane
        .edges
        .iter()
        .filter(|(p_from, _)| p_from.x == 0)
        .flat_map(|(_, pws)| {
            pws.iter()
                .filter(|(p_to, _)| p_to.x == &final_mundane.width - 1)
        })
        .map(|(_, w)| w.clone())
        .min()
        .unwrap()
        - 1
}

fn part2(rooms: Vec<Room>) -> i64 {
    5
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
        .map(|input_path| read_schematic(input_path))
        .map(|rooms| (part1(rooms.clone()), part2(rooms)))
        .unwrap(),
    );
}
