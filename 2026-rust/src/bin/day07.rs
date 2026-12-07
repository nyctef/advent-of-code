use std::collections::HashMap;

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;
use regex::Regex;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 7)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (String, String) {
    let at_re = Regex::new(r"(\w+) is at (\d+),(\d+)").unwrap();
    let from_re = Regex::new(r"(\w+) is ([+\-\d]+),([+\-\d]+) from (\w+)").unwrap();
    let between_re = Regex::new(r"(\w+) is between (\w+) and (\w+)").unwrap();

    let instrs: HashMap<String, Vec<Pos>> = input
        .trim()
        .lines()
        .map(|l| {
            if let Some((_, [id, x, y])) = at_re.captures(l).map(|c| c.extract()) {
                vec![(
                    id.to_owned(),
                    Pos::At(x.parse().unwrap(), y.parse().unwrap()),
                )]
            } else if let Some((_, [id, dx, dy, id2])) = from_re.captures(l).map(|c| c.extract()) {
                let dx = dx.parse().unwrap();
                let dy = dy.parse().unwrap();
                let id2 = id2.to_owned();
                let id = id.to_owned();
                vec![
                    (id.to_owned(), Pos::From(dx, dy, id2.clone())),
                    (id2.clone(), Pos::From(-dx, -dy, id)),
                ]
            } else if let Some((_, [id, id1, id2])) = between_re.captures(l).map(|c| c.extract()) {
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
        .collect();

    // dbg!(
    //     &instrs
    //         .iter()
    //         .sorted()
    //         .map(|i| format!("{:?}", i))
    //         .collect_vec()
    // );

    let (x, y) = resolve(&instrs, "SHOVEL");
    let part1 = format!("{x},{y}");

    let (x, y) = resolve(&instrs, "X");
    let part2 = format!("{x},{y}");

    (part1, part2)
}

fn resolve(instrs: &HashMap<String, Pos>, start: &str) -> (i64, i64) {
    println!("resolve {start}");
    let entry = instrs
        .get(start)
        .expect(&format!("trying to get {start}"))
        .clone();
    match entry {
        Pos::At(x, y) => (x, y),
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
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, "10185,13797");
    assert_eq!(part2, 0);
}
