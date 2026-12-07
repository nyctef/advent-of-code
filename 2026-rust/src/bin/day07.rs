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

fn solve_for(input: &str) -> (String, u64) {
    let mut part1 = "???".to_string();
    let mut part2 = 0;

    let at_re = Regex::new(r"(\w+) is at (\d+),(\d+)").unwrap();
    let from_re = Regex::new(r"(\w+) is ([+\-\d]+),([+\-\d]+) from (\w+)").unwrap();
    let between_re = Regex::new(r"(\w+) is between (\w+) and (\w+)").unwrap();

    let instrs: HashMap<String, Pos> = input
        .trim()
        .lines()
        .map(|l| {
            if let Some((_, [id, x, y])) = at_re.captures(l).map(|c| c.extract()) {
                (
                    id.to_owned(),
                    Pos::At(x.parse().unwrap(), y.parse().unwrap()),
                )
            } else if let Some((_, [id, dx, dy, id2])) = from_re.captures(l).map(|c| c.extract()) {
                (
                    id.to_owned(),
                    Pos::From(dx.parse().unwrap(), dy.parse().unwrap(), id2.to_owned()),
                )
            } else if let Some((_, [id, id1, id2])) = between_re.captures(l).map(|c| c.extract()) {
                (id.to_owned(), Pos::Between(id1.to_owned(), id2.to_owned()))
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
    part1 = format!("{x},{y}");

    (part1, part2)
}

fn resolve(instrs: &HashMap<String, Pos>, start: &str) -> (i64, i64) {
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
    }
}

#[derive(Debug, PartialEq, Eq, Clone, PartialOrd, Ord)]
enum Pos {
    At(i64, i64),
    From(i64, i64, String),
    Between(String, String),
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
