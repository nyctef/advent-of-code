use aoc_2026::util::*;
use color_eyre::eyre::Result;
use image::{Rgb, RgbImage};
use itertools::Itertools;
use regex::Regex;
use std::{
    collections::{HashMap, HashSet},
    fs::File,
    io::Write,
};
use z3::{
    Params, SatResult, Solver,
    ast::{Bool, Int, Real},
};

use crate::Pos::{Between, Extend};

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 7)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (String, String) {
    let at_re = Regex::new(r"^(\w+) is at (\d+),(\d+)$").unwrap();
    let from_re = Regex::new(r"^(\w+) is ([+\-\d]+),([+\-\d]+) from (\w+)$").unwrap();
    let between_re = Regex::new(r"^(\w+) is between (\w+) and (\w+)$").unwrap();

    let mut instrs: HashMap<String, Vec<Pos>> = HashMap::new();

    input
        .trim()
        .lines()
        .flat_map(|l| {
            if let Some([id, x, y]) = captures(&at_re, l) {
                vec![(
                    id.to_owned(),
                    Pos::At(x.parse().unwrap(), y.parse().unwrap()),
                )]
            } else if let Some([id, dx, dy, id2]) = captures(&from_re, l) {
                let dx = dx.parse().unwrap();
                let dy = dy.parse().unwrap();
                let id2 = id2.to_owned();
                let id = id.to_owned();
                vec![
                    (id.to_owned(), Pos::From(dx, dy, id2.clone())),
                    // (id2.clone(), Pos::From(-dx, -dy, id)),
                ]
            } else if let Some([id, id1, id2]) = captures(&between_re, l) {
                // id is between id1 and id2
                // extend id1 -> id to get id2
                // extend id2 -> id to get id1
                vec![
                    (id.to_owned(), Pos::Between(id1.to_owned(), id2.to_owned())),
                    (id2.to_owned(), Pos::Extend(id1.to_owned(), id.to_owned())),
                    (id1.to_owned(), Pos::Extend(id2.to_owned(), id.to_owned())),
                ]
            } else {
                panic!("don't know how to parse {l}");
            }
        })
        .for_each(|(k, v)| {
            instrs.entry(k).or_default().push(v);
        });

    // dbg!(
    //     &instrs
    //         .iter()
    //         .sorted()
    //         .map(|i| format!("{:?}", i))
    //         .collect_vec()
    // );

    let (x, y) = resolve(&instrs, "SHOVEL", HashSet::new(), 0).unwrap();
    let part1 = format!("{x},{y}");

    // draw_image(&instrs);
    // draw_graph(&instrs);

    // resolve_p2(&instrs);

    let part2 = try_with_z3(&instrs);

    // let (x, y) = resolve(&instrs, "X", HashSet::new(), 0).unwrap();
    // let part2 = format!("{x},{y}");

    (part1, part2)
}

fn captures<'a, const N: usize>(re: &Regex, line: &'a str) -> Option<[&'a str; N]> {
    re.captures(line).map(|c| {
        let (_whole, groups) = c.extract();
        groups
    })
}

#[allow(unused)]
fn try_with_z3(instrs: &HashMap<String, Vec<Pos>>) -> String {
    let part2 = "???".to_owned();

    let solver = Solver::new();
    let mut lookup: HashMap<String, Real> = HashMap::new();

    // TEMP: try setting x to a random value to see if z3 still thinks it's sat
    // let x_x = lookup_var(&mut lookup, format!("X_x"));
    // let x_y = lookup_var(&mut lookup, format!("X_y"));
    // solver.assert(x_x.eq(10010));
    // solver.assert(x_y.eq(1));

    let mut n = 0;
    let mut tracked: HashMap<Bool, Bool> = HashMap::new();
    let mut track = |c: Bool| {
        let label = Bool::new_const(format!("c{n}"));
        // println!("c{n}: {c}");
        solver.assert_and_track(&c, &label);

        tracked.insert(label, c);
        n += 1;
    };

    for (id, poss) in instrs.into_iter() {
        let id_x = lookup_var(&mut lookup, format!("{id}_x"));
        let id_y = lookup_var(&mut lookup, format!("{id}_y"));
        for pos in poss.iter() {
            match pos {
                Pos::At(x, y) => {
                    track(id_x.eq(Real::from_rational(*x, 1)));
                    track(id_y.eq(Real::from_rational(*y, 1)));
                }
                Pos::From(dx, dy, other) => {
                    let other_x = lookup_var(&mut lookup, format!("{other}_x"));
                    let other_y = lookup_var(&mut lookup, format!("{other}_y"));

                    track(id_x.eq(other_x + Real::from_rational(*dx, 1)));
                    track(id_y.eq(other_y + Real::from_rational(*dy, 1)));
                }
                Pos::Between(other1, other2) => {
                    let other1_x = lookup_var(&mut lookup, format!("{other1}_x"));
                    let other1_y = lookup_var(&mut lookup, format!("{other1}_y"));
                    let other2_x = lookup_var(&mut lookup, format!("{other2}_x"));
                    let other2_y = lookup_var(&mut lookup, format!("{other2}_y"));

                    track(
                        (id_x.clone() * Real::from_rational(2, 1)).eq(other1_x.clone() + other2_x),
                    );
                    track(
                        (id_y.clone() * Real::from_rational(2, 1)).eq(other1_y.clone() + other2_y),
                    );
                }
                Pos::Extend(_, _) => { /* skip */ }
            }
        }
    }

    let mut params = Params::new();
    params.set_bool("core.minimize", true);
    solver.set_params(&params);

    let result = solver.check();

    if result == SatResult::Sat {
        let x_x = lookup_var(&mut lookup, "X_x".to_owned());
        let x_y = lookup_var(&mut lookup, "X_y".to_owned());
        for [xx, yy] in solver.solutions(&[x_x, x_y], false).take(1000) {
            let xx = xx.as_rational().unwrap();
            let yy = yy.as_rational().unwrap();
            println!("{xx:?},{yy:?}");
            // part2 = format!("{xx},{xy}");
        }
    } else {
        for label in solver.get_unsat_core() {
            println!("{label}: {}", tracked[&label]);
        }
        panic!("not sat: {result:?}");
    }
    part2
}

fn lookup_var(l: &mut HashMap<String, Real>, name: String) -> Real {
    l.entry(name.clone())
        .or_insert_with(|| Real::fresh_const(&name))
        .clone()
}

#[allow(unused)]
fn draw_graph(instrs: &HashMap<String, Vec<Pos>>) {
    let instrs_vec = instrs.iter().collect_vec();
    let mut points: Vec<(String, u32, u32)> = vec![];
    for id in instrs.keys() {
        if let Some((x, y)) = resolve(instrs, id, HashSet::new(), 0) {
            points.push((id.clone(), x as u32, y as u32));
        }
    }

    let mut f = File::create("./scratch/7graph.dot").expect("creating graph file");

    writeln!(f, "graph G {{");
    writeln!(f, "layout=sfdp; overlap=false;");

    for (id, x, y) in &points {
        writeln!(f, "p{id} [label=\"{id}: {x},{y}\";color=\"lightgreen\"]");
    }

    for (id, poss) in instrs_vec {
        for (i, pos) in poss.iter().enumerate() {
            if matches!(pos, Extend(_, _)) {
                continue;
            }

            let descr = describe_pos(pos);

            let mut referenced = extract_referenced_ids(pos);
            referenced.push(id.clone());

            let color = if referenced
                .iter()
                .all(|r| points.iter().filter(|(p, _, _)| p == r).next().is_some())
            {
                "green"
            } else {
                "red"
            };

            writeln!(
                f,
                "{id}_{i} [label=\"{id} {i} | {descr}\"; color=\"{color}\"]"
            );

            for other in referenced {
                writeln!(f, "{id}_{i} -- p{other}");
            }
        }
    }

    writeln!(f, "}}");
}

fn extract_referenced_ids(pos: &Pos) -> Vec<String> {
    match pos {
        Pos::At(_, _) => vec![],
        Pos::From(_, _, id) => vec![id.clone()],
        Pos::Between(id1, id2) => vec![id1.clone(), id2.clone()],
        Pos::Extend(id1, id2) => vec![id1.clone(), id2.clone()],
    }
}

fn describe_pos(pos: &Pos) -> String {
    match pos {
        Pos::At(x, y) => format!("at {x},{y}"),
        Pos::From(x, y, id) => format!("{x},{y} from {id}"),
        Pos::Between(id1, id2) => format!("between {id1} and {id2}"),
        Pos::Extend(id1, id2) => format!("extend {id1} past {id2}"),
    }
}

fn resolve_p2(instrs: &HashMap<String, Vec<Pos>>) {
    let mut resolved_points: HashMap<String, (u32, u32)> = HashMap::new();
    for id in instrs.keys() {
        if let Some((x, y)) = resolve(instrs, id, HashSet::new(), 0) {
            resolved_points.insert(id.clone(), (x as u32, y as u32));
        }
    }

    let all_points: HashSet<String> = instrs
        .iter()
        .flat_map(|(k, v)| {
            let mut result = vec![k.clone()];
            result.extend(v.iter().flat_map(|pos| extract_referenced_ids(pos)));
            result
        })
        .collect();

    // // map from self to parent
    // let mut line_sets: HashMap<String, String> = all_points
    //     .into_iter()
    //     .map(|p|
    //         // self, parent
    //         (p.clone(), p))
    //     .collect();

    // for (id, poss) in instrs {
    //     for pos in poss {
    //         match (pos) {
    //             Between(id1, id2) => {
    //                 union_set_union(&mut line_sets, id, id1);
    //                 union_set_union(&mut line_sets, id1, id2);
    //             }
    //             _ => (),
    //         }
    //     }
    // }

    // let mut lines: HashMap<String, Vec<String>> = HashMap::new();
    // line_sets.into_iter().for_each(|(id, line_set)| {
    //     let entry = lines.entry(line_set);
    //     entry.or_default().push(id);
    // });

    let betweens = instrs
        .iter()
        .flat_map(|(k, v)| v.iter().map(|x| (k.clone(), x)))
        .filter(|(_, p)| matches!(p, Between(_, _)))
        .collect_vec();

    let mut colinears: Vec<HashSet<String>> = vec![];

    for (id1, b1) in &betweens {
        for (id2, b2) in &betweens {
            let mut b1s = HashSet::new();
            b1s.insert(id1.clone());
            b1s.extend(extract_referenced_ids(&b1));
            let mut b2s = HashSet::new();
            b2s.insert(id2.clone());
            b2s.extend(extract_referenced_ids(&b2));

            let intersec = b1s.intersection(&b2s).collect_vec();
            if intersec.len() > 1 {
                println!("found a bunch of colinear ids: {intersec:?}");
                let mut found = false;

                for cl in &mut colinears {
                    if cl.iter().filter(|c| intersec.contains(&c)).count() >= 2 {
                        println!("  which are also collinear with {cl:?}");
                        cl.extend(intersec.iter().map(|&x| x.clone()));
                        found = true;
                    }
                }
                if !found {
                    let mut cl = HashSet::new();
                    println!("  which start a new group");
                    // we've determined that b1 and b2 are collinear, so we should be able to start a new group with the whole lot
                    cl.extend(b1s.iter().map(|x| x.clone()));
                    cl.extend(b2s.iter().map(|x| x.clone()));
                    colinears.push(cl);
                }
            } else if intersec.len() == 1 {
                println!("found a point on both {b1:?} and {b2:?}: {}", intersec[0]);
            }
        }
    }

    let with_resolved = colinears
        .iter()
        .map(|v| v.iter().map(|x| (x, resolved_points.get(x))).collect_vec())
        .sorted_by_key(|v| v.len())
        .collect_vec();

    println!("\n\n");
    for wr in &with_resolved {
        println!("{wr:?}");
    }
    println!("\n\n");

    // println!("{with_resolved:#?}",);

    for c1 in &with_resolved {
        for c2 in &with_resolved {
            if c1 == c2 {
                continue;
            }
            let c1_ids = c1.iter().map(|(i, _)| i).collect_vec();
            let c2_ids = c2.iter().map(|(i, _)| i).collect_vec();

            let ids_overlap = c1_ids
                .iter()
                .filter(|c1i| c2_ids.contains(c1i))
                .collect_vec();
            if ids_overlap.is_empty() {
                continue;
            }

            // I suppose it's possible to get more than one id here,
            // but that would presumably mean two IDs refer to the same point
            assert!(ids_overlap.len() == 1);

            let id_overlap = ids_overlap[0];

            let c1_points = c1.iter().filter_map(|(_, p)| *p).collect_vec();
            let c2_points = c2.iter().filter_map(|(_, p)| *p).collect_vec();

            if resolved_points.contains_key(**id_overlap) {
                // location already known
                println!(
                    "{id_overlap:?} location already known (would use {c1_points:?} and {c2_points:?})"
                );
                continue;
            }

            if c1_points.len() < 2 || c2_points.len() < 2 {
                println!(
                    "not enough points on both lines to find an intersection: {c1_points:?} and {c2_points:?}"
                );
                continue;
            }

            println!("want to figure out {id_overlap:?} using {c1_points:?} and {c2_points:?}");

            if c1_points.len() >= 3 {
                // sanity check
                assert!(
                    check_are_collinear(*c1_points[0], *c1_points[1], *c1_points[2]),
                    "should be collinear: {:?}",
                    &c1_points[..3]
                );
            }
        }
    }

    // println!("{colinears:#?}");
}

fn check_are_collinear(x: (u32, u32), y: (u32, u32), z: (u32, u32)) -> bool {
    // https://math.stackexchange.com/questions/405966/
    return (y.1 as i64 - x.1 as i64) * (z.0 as i64 - y.0 as i64)
        == (z.1 as i64 - y.1 as i64) * (y.0 as i64 - x.0 as i64);
}

fn union_set_union<'a>(parents: &'a mut HashMap<String, String>, i: &'a String, j: &'a String) {
    let root_i = union_set_find(parents, i);
    let root_j = union_set_find(parents, j);

    if root_i == root_j {
        return; //already same set
    }

    parents.insert(root_i.clone(), root_j.clone());
}

fn union_set_find<'a>(parents: &'a HashMap<String, String>, start: &'a String) -> &'a String {
    let p = &parents[start];
    return if p != start {
        union_set_find(parents, &p)
    } else {
        start
    };
}

#[allow(unused)]
fn draw_image(instrs: &HashMap<String, Vec<Pos>>) {
    let mut points: HashMap<String, (u32, u32)> = HashMap::new();
    for id in instrs.keys() {
        if let Some((x, y)) = resolve(instrs, id, HashSet::new(), 0) {
            points.insert(id.clone(), (x as u32, y as u32));
        }
    }
    let max_x = points.values().map(|&(x, _)| x).max().unwrap();
    let max_y = points.values().map(|&(_, y)| y).max().unwrap();

    let mut img = RgbImage::from_pixel(max_x + 1, max_y + 1, Rgb([255, 255, 255]));
    for (x, y) in points.values() {
        //img.put_pixel(x, y, Rgb([0, 0, 0]));
        imageproc::drawing::draw_filled_circle_mut(
            &mut img,
            (*x as i32, *y as i32),
            20,
            Rgb([0, 0, 0]),
        );
    }

    for (i, pos) in instrs.iter() {
        for p in pos {
            match p {
                Pos::At(_, _) => { /* skip */ }
                Pos::From(_, _, other) => {
                    if let Some(p1) = points.get(i)
                        && let Some(p2) = points.get(other)
                    {
                        imageproc::drawing::draw_line_segment_mut(
                            &mut img,
                            (p1.0 as f32, p1.1 as f32),
                            (p2.0 as f32, p2.1 as f32),
                            Rgb([0, 0, 0]),
                        );
                    }
                }
                Pos::Between(i1, i2) => {
                    if let Some(p1) = points.get(i1)
                        && let Some(p2) = points.get(i2)
                    {
                        imageproc::drawing::draw_line_segment_mut(
                            &mut img,
                            (p1.0 as f32, p1.1 as f32),
                            (p2.0 as f32, p2.1 as f32),
                            Rgb([0, 0, 0]),
                        );
                    }
                }
                Pos::Extend(_, _) => { /* skip */ }
            }
        }
    }

    img.save("scratch/points.png").unwrap();
}

/*

fn resolve(instrs: &HashMap<String, Vec<Pos>>, target: &str) -> (i64, i64) {
    let mut q = VecDeque::new();
    let mut seen = HashSet::new();
    seen.insert(target.to_owned());
    q.push_back((target.to_owned(), seen));

    while let Some((n, s)) = q.pop_front() {
        let s2 = s.clone();
        if !s2.insert(n) {
            continue;
        }

        let entry = instrs.get(&n).expect(&format!("trying to get {n}")).clone();

        for p in entry {
            match p {
                Pos::At(x, y) => return (x, y),
                Pos::From(dx, dy, other) => {
                    let (x, y) = resolve(instrs, &other);
                    (x + dx, y + dy)
                }
                Pos::Between(id1, id2) => {
                    let (ax, ay) = resolve(instrs, &id1);
                    let (bx, by) = resolve(instrs, &id2);
                    (ax + ((bx - ax) / 2), ay + ((by - ay) / 2))
                }
                Pos::Extend(id1, id2) => {
                    let (ax, ay) = resolve(instrs, &id1);
                    let (bx, by) = resolve(instrs, &id2);
                    (ax + ((bx - ax) * 2), ay + ((by - ay) * 2))
                }
            }
        }
    }

    panic!("could not resolve {target}");
    // println!("resolve {start}");
}

*/

#[allow(clippy::only_used_in_recursion)]
fn resolve(
    instrs: &HashMap<String, Vec<Pos>>,
    start: &str,
    mut seen: HashSet<String>,
    indent: usize,
) -> Option<(i64, i64)> {
    if !seen.insert(start.to_owned()) {
        // hit a loop
        return None;
    }
    //let ind = str::repeat(" ", indent);
    //println!("{ind}resolve {start}");
    let entries = instrs
        .get(start)
        .unwrap_or_else(|| panic!("trying to {start}"))
        .clone();
    for entry in entries {
        //println!("{ind}-try {entry:?}");
        match entry {
            Pos::At(x, y) => return Some((x, y)),
            Pos::From(dx, dy, other) => {
                let x = resolve(instrs, &other, seen.clone(), indent + 1)
                    .map(|(x, y)| (x + dx, y + dy));
                if x.is_some() {
                    //println!("{ind} !! got {x:?}");
                    return x;
                }
            }
            Pos::Between(id1, id2) => {
                if let Some((ax, ay)) = resolve(instrs, &id1, seen.clone(), indent + 1)
                    && let Some((bx, by)) = resolve(instrs, &id2, seen.clone(), indent + 1)
                {
                    //println!("{ind} !! got {ax},{ay} {bx},{by}");
                    return Some((ax + ((bx - ax) / 2), ay + ((by - ay) / 2)));
                }
            }
            Pos::Extend(id1, id2) => {
                if let Some((ax, ay)) = resolve(instrs, &id1, seen.clone(), indent + 1)
                    && let Some((bx, by)) = resolve(instrs, &id2, seen.clone(), indent + 1)
                {
                    //println!("{ind} !! got {ax},{ay} {bx},{by}");
                    return Some((ax + ((bx - ax) * 2), ay + ((by - ay) * 2)));
                }
            }
        }
    }
    // panic!();
    None
}

#[derive(Debug, PartialEq, Eq, Clone, PartialOrd, Ord)]
enum Pos {
    At(i64, i64),
    From(i64, i64, String),
    Between(String, String),
    Extend(String, String),
}

#[test]
fn test_example1() {
    let input = r###"
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
X is at 0,0
"###;
    let (part1, _) = solve_for(input);

    assert_eq!(part1, "10185,13797");
}

#[test]
fn test2() {
    let input = r###"
SHOVEL is at 0,0
A is at 1,1
B is at 2,2
B is between A and X
"###;
    let (_, part2) = solve_for(input);

    assert_eq!(part2, "3,3");
}

#[test]
fn test3() {
    let input = r###"
SHOVEL is at 0,0
A is at 1,1
B is at 2,2
B is -1,-1 from X
"###;
    let (_, part2) = solve_for(input);

    assert_eq!(part2, "3,3");
}
