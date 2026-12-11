use aoc_2026::util::*;
use color_eyre::eyre::Result;
use derive_more::Constructor;
use itertools::Itertools;
use regex::Regex;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 11)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (i64, u64) {
    let mut part1 = 0;
    let mut part2 = 0;

    let line_re =
        Regex::new(r"acc = (acc|[-\d]+) (?:[+-]) (acc|[-\d]+)(?: if acc (<|>) ([-\d]+))?").unwrap();

    let instrs = input
        .trim()
        .lines()
        .map(|l| {
            let m = line_re.captures(l).expect(&format!("parse line {l}"));

            // println!("{m:?}");
            let acc;
            let shift: i64;
            if &m[1] == "acc" {
                shift = m[2].parse().unwrap();
                acc = '+';
            } else {
                shift = m[1].parse().unwrap();
                acc = '-';
            };

            let condition = m.get(3).and_then(|x| x.as_str().chars().next());
            let check = m.get(4).map(|x| x.as_str().parse::<i64>().unwrap());

            Instr::new(acc, shift, condition, check)
        })
        .collect_vec();

    // dbg!(&instrs);

    let mut item = 2026;
    for &instr in &instrs {
        println!("{item} => {instr:?}");
        if let Some(cond) = instr.condition
            && let Some(check) = instr.check
        {
            if cond == '<' && item >= check || cond == '>' && item <= check {
                continue;
            }
        }

        if instr.acc == '+' {
            item = item + instr.shift;
        } else {
            item = instr.shift - item;
        }
    }

    part1 = item;

    (part1, part2)
}

#[derive(Debug, Eq, PartialEq, Clone, Copy, Constructor)]
struct Instr {
    acc: char, // + or -
    shift: i64,
    condition: Option<char>, // < or >
    check: Option<i64>,
}

#[test]
fn test_example1() {
    let input = r###"
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 3545);
    assert_eq!(part2, 0);
}
