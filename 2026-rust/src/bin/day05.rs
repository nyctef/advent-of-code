use std::collections::{HashSet, VecDeque};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 5)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, u64) {
    let mut part1 = 0;

    let instrs = parse(input);

    let mut seen: HashSet<u64> = HashSet::new();
    let start = (3, 0);
    let mut q = VecDeque::new();
    q.push_back(start);
    while let Some((turns, num)) = q.pop_front() {
        if !seen.insert(num) {
            continue;
        }

        part1 += num;

        if turns == 0 {
            continue;
        }

        for i in instrs.iter() {
            q.push_back((turns - 1, apply(*i, num as usize) as u64));
        }
    }

    let mut part2 = 0;

    let mut seen: HashSet<u64> = HashSet::new();
    let start = 0;
    let mut q = VecDeque::new();
    q.push_back(start);
    while let Some(num) = q.pop_front() {

        if num.to_string().len() > 4 {
            continue;
        }

        if !seen.insert(num) {
            continue;
        }

        part2 += num;

        for i in instrs.iter() {
            q.push_back( apply(*i, num as usize) as u64);
        }
    }

    (part1, part2)
}

#[derive(Debug, Eq, PartialEq, Clone, Copy)]
enum Instr {
    Append(u8),
    Mul(u8),
    Div(u8),
    Replace(char, char),
    Oct,
    Bksp,
}

fn parse(input: &str) -> Vec<Instr> {
    input
        .trim()
        .split(' ')
        .map(|i| {
            assert!(i.chars().next() == Some('[') && i.chars().last() == Some(']'));
            &i[1..i.len() - 1]
        })
        .map(|i| {
            if i == "oct" {
                Instr::Oct
            } else if i == "bksp" {
                Instr::Bksp
            } else if i.contains("->") {
                let (a, b) = i.split_once("->").unwrap();
                Instr::Replace(a.parse().unwrap(), b.parse().unwrap())
            } else if i.starts_with("/") {
                Instr::Div(i[1..].parse().unwrap())
            } else if i.starts_with("*") {
                Instr::Mul(i[1..].parse().unwrap())
            } else if let Ok(a) = i.parse::<u8>() {
                Instr::Append(a)
            } else {
                panic!("don't know how to parse {}", i);
            }
        })
        .collect_vec()
}

fn apply(i: Instr, x: usize) -> usize {
    match i {
        Instr::Append(a) => x * 10 + usize::from(a),
        Instr::Mul(a) => usize::from(a) * x,
        Instr::Div(a) => x / usize::from(a),
        Instr::Replace(a, b) => format!("{}", x).replace(a, &b.to_string()).parse().unwrap(),
        Instr::Oct => format!("{x:o}").parse().unwrap(),
        Instr::Bksp => {
            let str = format!("{x}");
            if str.len() <= 1 {
                0
            } else {
                str[0..str.len() - 1].parse().unwrap()
            }
        }
    }
}

#[test]
fn test_example1() {
    let input = r###"
[9] [*9] [/2] [1->9] [oct] [bksp]
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 4268);
    assert_eq!(part2, 35332647);
}

#[test]
fn test_instrs() {
    assert_eq!(apply(Instr::Append(3), 3), 33);
    assert_eq!(apply(Instr::Append(4), 3), 34);
    assert_eq!(apply(Instr::Mul(11), 123), 1353);
    assert_eq!(apply(Instr::Div(7), 16), 2);
    assert_eq!(apply(Instr::Replace('1', '8'), 101), 808);
    assert_eq!(apply(Instr::Oct, 123), 173);
    assert_eq!(apply(Instr::Oct, 173), 255);
    assert_eq!(apply(Instr::Bksp, 173), 17);
}
