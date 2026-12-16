use std::collections::HashSet;
use std::env;
use std::fmt::Display;
use std::fs;
use std::path;

type Pcb = Vec<Vec<char>>;

fn read_pcb<P>(filename: P) -> Pcb
where
    P: AsRef<path::Path>,
{
    fs::read_to_string(filename)
        .unwrap_or(String::from(""))
        .lines()
        .map(|x| x.chars().collect())
        .collect()
}

fn time_to_print(pcb: &Pcb) -> i64 {
    let mut time = 0;
    for j in 0..pcb.len() {
        let row = &pcb[j];
        for i in 0..row.len() {
            time += (j + 1 + i * 1000)
                * match row[i] {
                    '|' => 2,
                    '-' => 3,
                    'F' => 5,
                    '7' => 7,
                    'L' => 11,
                    'J' => 13,
                    _ => 0,
                }
        }
    }
    time as i64
}

fn possible_char(pcb: &Pcb, p: &(usize, usize)) -> HashSet<char> {
    let i = p.0;
    let j = p.1;
    let mut possible: HashSet<char> = HashSet::from(['|', '-', 'F', '7', 'L', 'J']);
    if j == 0
        || pcb[j - 1][i] == '#'
        || pcb[j - 1][i] == '-'
        || pcb[j - 1][i] == 'L'
        || pcb[j - 1][i] == 'J'
    {
        possible.remove(&'|');
        possible.remove(&'L');
        possible.remove(&'J');
    }
    if j == pcb.len() - 1
        || pcb[j + 1][i] == '#'
        || pcb[j + 1][i] == '-'
        || pcb[j + 1][i] == 'F'
        || pcb[j + 1][i] == '7'
    {
        possible.remove(&'|');
        possible.remove(&'F');
        possible.remove(&'7');
    }
    if i == 0
        || pcb[j][i - 1] == '#'
        || pcb[j][i - 1] == '|'
        || pcb[j][i - 1] == '7'
        || pcb[j][i - 1] == 'J'
    {
        possible.remove(&'-');
        possible.remove(&'7');
        possible.remove(&'J');
    }
    if i == pcb[j].len() - 1
        || pcb[j][i + 1] == '#'
        || pcb[j][i + 1] == '|'
        || pcb[j][i + 1] == 'F'
        || pcb[j][i + 1] == 'L'
    {
        possible.remove(&'-');
        possible.remove(&'F');
        possible.remove(&'L');
    }
    if i > 0 && (pcb[j][i - 1] == 'F' || pcb[j][i - 1] == 'L' || pcb[j][i - 1] == '-') {
        possible.remove(&'|');
        possible.remove(&'F');
        possible.remove(&'L');
    }
    if i < pcb[j].len() - 1
        && (pcb[j][i + 1] == '7' || pcb[j][i + 1] == 'J' || pcb[j][i + 1] == '-')
    {
        possible.remove(&'|');
        possible.remove(&'7');
        possible.remove(&'J');
    }
    if j > 0 && (pcb[j - 1][i] == 'F' || pcb[j - 1][i] == '7' || pcb[j - 1][i] == '|') {
        possible.remove(&'-');
        possible.remove(&'F');
        possible.remove(&'7');
    }
    if j < pcb.len() - 1 && (pcb[j + 1][i] == 'L' || pcb[j + 1][i] == 'J' || pcb[j + 1][i] == '|') {
        possible.remove(&'-');
        possible.remove(&'L');
        possible.remove(&'J');
    }
    possible
}

fn deduce(pcb: &mut Pcb) -> bool {
    let mut done = false;
    let mut changed = false;
    while !done {
        done = true;
        for j in 0..pcb.len() {
            for i in 0..pcb[j].len() {
                if pcb[j][i] != '.' {
                    continue;
                }
                let possible = possible_char(pcb, &(i, j));
                if possible.len() == 1 {
                    pcb[j][i] = possible.iter().next().unwrap().clone();
                    changed = true;
                    done = false;
                }
            }
        }
    }
    changed
}

fn connected_to(pcb: &Pcb, p: &(usize, usize)) -> Option<Vec<(usize, usize)>> {
    match pcb[p.1][p.0] {
        '|' => Option::Some(vec![(p.0, p.1 - 1), (p.0, p.1 + 1)]),
        '-' => Option::Some(vec![(p.0 - 1, p.1), (p.0 + 1, p.1)]),
        'L' => Option::Some(vec![(p.0, p.1 - 1), (p.0 + 1, p.1)]),
        'J' => Option::Some(vec![(p.0, p.1 - 1), (p.0 - 1, p.1)]),
        '7' => Option::Some(vec![(p.0, p.1 + 1), (p.0 - 1, p.1)]),
        'F' => Option::Some(vec![(p.0, p.1 + 1), (p.0 + 1, p.1)]),
        _ => Option::None,
    }
}

fn next_point(pcb: &Pcb, prev: &(usize, usize), cur: &(usize, usize)) -> Option<(usize, usize)> {
    connected_to(pcb, cur)
        .map(|ps| ps.iter().filter(|&p| p != prev).nth(0).map(|x| x.clone()))
        .flatten()
}

fn follow_loop(pcb: &Pcb, first: &(usize, usize)) -> Option<Vec<(usize, usize)>> {
    let mut l: Vec<(usize, usize)> = vec![*first];
    let mut prev = first.clone();
    let mbcur = connected_to(pcb, first);
    if mbcur.is_none() {
        return Option::None;
    }
    let mut cur = mbcur
        .map(|x| x.into_iter().nth(0))
        .flatten()
        .unwrap()
        .clone();
    while cur != *first {
        l.push(cur.clone());
        let mbnext = next_point(&pcb, &prev, &cur);
        if mbnext.is_none() {
            return Option::None;
        }
        let next = mbnext.unwrap();
        prev = cur;
        cur = next;
    }
    Option::Some(l)
}

fn load_loops(pcb: &Pcb) -> Option<Vec<Vec<(usize, usize)>>> {
    let mut loops = Vec::new();
    let mut added: HashSet<(usize, usize)> = HashSet::new();

    for j in 0..pcb.len() {
        for i in 0..pcb[j].len() {
            if !added.contains(&(i, j)) && pcb[j][i] != '#' {
                let mbl = follow_loop(&pcb, &(i, j));
                if mbl.is_none() {
                    return Option::None;
                }
                let l = mbl.unwrap();
                loops.push(l.clone());
                added.extend(l.into_iter());
            }
        }
    }

    Option::Some(loops)
}

fn rewire_connection(
    pcb: &mut Pcb,
    p1: &(usize, usize),
    p2: &(usize, usize),
    p3: &(usize, usize),
    p4: &(usize, usize),
) -> () {
    match pcb[p1.1][p1.0] {
        '7' => pcb[p1.1][p1.0] = '-',
        '|' => pcb[p1.1][p1.0] = 'L',
        'L' => pcb[p1.1][p1.0] = '|',
        '-' => pcb[p1.1][p1.0] = '7',
        _ => {
            panic!(
                "wrong p1: {0:?} in rewire_connection: {1}",
                p1, pcb[p1.1][p1.0]
            );
        }
    }
    match pcb[p2.1][p2.0] {
        'F' => pcb[p2.1][p2.0] = '-',
        '|' => pcb[p2.1][p2.0] = 'J',
        'J' => pcb[p2.1][p2.0] = '|',
        '-' => pcb[p2.1][p2.0] = 'F',
        _ => {
            panic!(
                "wrong p2: {0:?} in rewire_connection: {1}",
                p2, pcb[p2.1][p2.0]
            );
        }
    }
    match pcb[p3.1][p3.0] {
        'J' => pcb[p3.1][p3.0] = '-',
        '|' => pcb[p3.1][p3.0] = 'F',
        'F' => pcb[p3.1][p3.0] = '|',
        '-' => pcb[p3.1][p3.0] = 'J',
        _ => {
            panic!(
                "wrong p3: {0:?} in rewire_connection: {1}",
                p3, pcb[p3.1][p3.0]
            );
        }
    }
    match pcb[p4.1][p4.0] {
        'L' => pcb[p4.1][p4.0] = '-',
        '|' => pcb[p4.1][p4.0] = '7',
        '7' => pcb[p4.1][p4.0] = '|',
        '-' => pcb[p4.1][p4.0] = 'L',
        _ => {
            panic!(
                "wrong p4: {0:?} in rewire_connection: {1}",
                p4, pcb[p4.1][p4.0]
            );
        }
    }
}

fn detect_connection(
    original_pcb: &Pcb,
    loop1: &Vec<(usize, usize)>,
    loop2: &Vec<(usize, usize)>,
) -> Option<(
    (usize, usize),
    (usize, usize),
    (usize, usize),
    (usize, usize),
)> {
    for i in 0..loop1.len() {
        let loop1_p1 = loop1[i];
        let loop1_p2 = loop1[(i + 1) % loop1.len()];
        if original_pcb[loop1_p1.1][loop1_p1.0] != '.'
            || original_pcb[loop1_p2.1][loop1_p2.0] != '.'
        {
            continue;
        }
        for j in 0..loop2.len() {
            let loop2_p1 = loop2[j];
            let loop2_p2 = loop2[(j + 1) % loop2.len()];
            let mut ps = vec![loop1_p1, loop1_p2, loop2_p1, loop2_p2];
            ps.sort_by_key(|(x, y)| (y.clone(), x.clone()));
            if original_pcb[loop2_p1.1][loop2_p1.0] != '.'
                || original_pcb[loop2_p2.1][loop2_p2.0] != '.'
            {
                continue;
            }
            let di1 = loop1_p1.0.abs_diff(loop2_p1.0);
            let di2 = loop1_p2.0.abs_diff(loop2_p2.0);
            let dj1 = loop1_p1.1.abs_diff(loop2_p1.1);
            let dj2 = loop1_p2.1.abs_diff(loop2_p2.1);
            if di1 == di2 && dj1 == dj2 && (di1 == 1 && dj1 == 0 || di1 == 0 && dj1 == 1) {
                return Option::Some((ps[0], ps[1], ps[2], ps[3]));
            }
            let di1_rev = loop1_p1.0.abs_diff(loop2_p2.0);
            let di2_rev = loop1_p2.0.abs_diff(loop2_p1.0);
            let dj1_rev = loop1_p1.1.abs_diff(loop2_p2.1);
            let dj2_rev = loop1_p2.1.abs_diff(loop2_p1.1);
            if di1_rev == di2_rev
                && dj1_rev == dj2_rev
                && (di1_rev == 1 && dj1_rev == 0 || di1_rev == 0 && dj1_rev == 1)
            {
                return Option::Some((ps[0], ps[1], ps[2], ps[3]));
            }
        }
    }
    Option::None
}

fn connect_loops(
    pcb: &mut Pcb,
    original_pcb: &Pcb,
    loop1: &Vec<(usize, usize)>,
    loop2: &Vec<(usize, usize)>,
) -> bool {
    //detect connection
    let mb_connection = detect_connection(original_pcb, loop1, loop2);
    if mb_connection.is_none() {
        return false;
    }
    let (loop1_p1, loop1_p2, loop2_p1, loop2_p2) = mb_connection.unwrap();
    //rewire connection
    rewire_connection(pcb, &loop1_p1, &loop1_p2, &loop2_p1, &loop2_p2);
    true
}

fn show_pcb(pcb: &Pcb) -> String {
    pcb.into_iter()
        .map(|cs| cs.iter().collect::<String>())
        .collect::<Vec<String>>()
        .join("\n")
}

fn detect_hole(pcb: &Pcb, p0: &(usize, usize)) -> HashSet<(usize, usize)> {
    let mut all_cells: HashSet<(usize, usize)> = HashSet::from([p0.clone()]);
    let mut front = HashSet::from([p0.clone()]);

    while front.len() > 0 {
        let new_front: HashSet<(usize, usize)> = front
            .iter()
            .flat_map(|p| {
                let mut ps: HashSet<(usize, usize)> = HashSet::new();
                if p.0 > 0 && pcb[p.1][p.0 - 1] == '.' {
                    ps.insert((p.0 - 1, p.1));
                }
                if p.0 < pcb[0].len() - 1 && pcb[p.1][p.0 + 1] == '.' {
                    ps.insert((p.0 + 1, p.1));
                }
                if p.1 > 0 && pcb[p.1 - 1][p.0] == '.' {
                    ps.insert((p.0, p.1 - 1));
                }
                if p.1 < pcb.len() - 1 && pcb[p.1 + 1][p.0] == '.' {
                    ps.insert((p.0, p.1 + 1));
                }

                ps
            })
            .filter(|p| !all_cells.contains(p))
            .collect();
        all_cells.extend(new_front.iter());
        front = new_front;
    }

    all_cells
}

fn fill_hole(pcb: &mut Pcb, hole: &HashSet<(usize, usize)>) -> bool {
    if hole.is_empty() {
        return true;
    }
    let p = hole.clone().into_iter().next().unwrap();
    let rest: HashSet<(usize, usize)> = hole.iter().skip(1).map(|x| x.clone()).collect();
    let possible = possible_char(pcb, &p);
    if possible.is_empty() {
        return false;
    }
    for c in possible {
        let old_c = pcb[p.1][p.0];
        pcb[p.1][p.0] = c;
        let mb_loop = follow_loop(pcb, &p);
        // a bit of heuristic are there. We are fine with non-trivial holes and don't have to
        // backtrack all the holes back in case we have some
        // loops. We will remove these loops later. But when loop doesn't have any connections with
        // other loops we are dommed. Proper solution is to analyze loop if it formed to see there
        // are places where it can be connected. But this also work in most cases
        if (mb_loop.is_none() || hole.len() == 1 && mb_loop.unwrap().len() > 8)
            && fill_hole(pcb, &rest)
        {
            return true;
        }
        pcb[p.1][p.0] = old_c;
    }
    return false;
}

fn resolve_hole(pcb: &mut Pcb, p0: &(usize, usize)) -> () {
    let all_cells = detect_hole(&pcb, p0);
    fill_hole(pcb, &all_cells);
}

fn part1(pcb: Pcb) -> i64 {
    let mut pcb_c = pcb.clone();
    deduce(&mut pcb_c);
    time_to_print(&pcb_c)
}

fn part2(pcb: Pcb) -> i64 {
    let mut pcb_c = pcb.clone();
    // prepare pcb
    deduce(&mut pcb_c);
    // build loops
    for j in 0..pcb_c.len() {
        for i in 0..pcb_c[j].len() {
            if pcb[j][i] == '.' {
                resolve_hole(&mut pcb_c, &(i, j));
            }
        }
    }
    // connect loops
    let mut done = false;
    while !done {
        let mbloops = load_loops(&pcb_c);
        done = mbloops.is_none() || mbloops.clone().unwrap().len() == 1;
        let loops = mbloops.unwrap();
        println!("loops left: {0}", loops.len());
        if !done {
            let mut connected = false;
            for i in 0..(loops.len() - 1) {
                for j in (i + 1)..loops.len() {
                    if connect_loops(&mut pcb_c, &pcb, &loops[i], &loops[j]) {
                        connected = true;
                        break;
                    }
                }
                if connected {
                    break;
                }
            }
        }
    }
    println!("{0}\n", show_pcb(&pcb_c));
    time_to_print(&pcb_c)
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
        .map(|input_path| read_pcb(input_path))
        .map(|pcb| (part1(pcb.clone()), part2(pcb)))
        .unwrap(),
    );
}
