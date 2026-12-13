#![allow(clippy::redundant_field_names)] // https://github.com/rust-lang/rust-clippy/issues/17525

use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet, hash_set};
use std::fmt::Debug;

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
    let line_re =
        Regex::new(r"acc = (acc|[-\d]+) (?:[+-]) (acc|[-\d]+)(?: if acc (<|>) ([-\d]+))?").unwrap();

    let mut instrs = input
        .trim()
        .lines()
        .map(|l| {
            let m = line_re
                .captures(l)
                .unwrap_or_else(|| panic!("parse line {l}"));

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

    // shift onto zero for simplicity
    // instrs.push(Instr::new('+', -2026, None, None));

    // for instr in &instrs {
    //     println!("{instr:?}");
    // }

    let mut item = 2026;
    for &instr in &instrs {
        // println!("{item} => {instr:?}");
        if let Some(cond) = instr.condition
            && let Some(check) = instr.check
            && (cond == '<' && item >= check || cond == '>' && item <= check)
        {
            continue;
        }

        item = apply(item, instr);
    }

    let part1 = item;

    let mut max_ranges = vec![Range::empty_zero(); instrs.len()];

    // start at the end with 2026 and shift about the range as appropriate

    let mut clipping_range = Range::single(2026);

    for (i, instr) in instrs.iter().enumerate().rev() {
        if instr.check.is_none() && instr.condition.is_none() {
            clipping_range = apply_backwards_to_range(clipping_range, instr);
        } else {
            let candidate = apply_backwards_to_range(clipping_range, instr);
            clipping_range = clipping_range.union_to_one(&candidate);
        }
        // println!("setting range at {i} to {clipping_range:?}");
        // expand just to try and avoid off-by-one errors: this is only a rough bound rather than an exact range anyway
        max_ranges[i] = clipping_range.expand(1);
    }

    for (i, range) in max_ranges.iter().enumerate() {
        println!("{i}: {range:?}");
    }

    let mut final_ranges = vec![(1, Range::full())];
    for (i, &instr) in instrs.iter().enumerate() {
        println!("---------");
        println!("instr {i}: {instr:?} len {}", final_ranges.len());

        final_ranges = final_ranges
            .iter()
            .map(|(c, r)| (*c, (r.clip_with(max_ranges[i]))))
            .collect_vec();

        if instr.check.is_none() && instr.condition.is_none() {
            // just shift all ranges
            final_ranges = final_ranges
                .into_iter()
                .map(|(c, r)| (c, apply_to_range(r, &instr)))
                .collect_vec()
        } else {
            final_ranges = final_ranges
                .into_iter()
                .flat_map(|(c, r)| {
                    let (remainder, matching) = if instr.condition.unwrap() == '>' {
                        //
                        r.split_to_right_at(instr.check.unwrap() + 1)
                    } else {
                        let (m, r) = r.split_to_right_at(instr.check.unwrap());
                        (r, m)
                    };

                    let matching = matching.map(|m| apply_to_range(m, &instr));

                    if remainder.is_none() {
                        return vec![(c, matching.unwrap())];
                    } else if matching.is_none() {
                        return vec![(c, remainder.unwrap())];
                    }

                    let (low, overlap, high) =
                        Range::overlap_and_tails(remainder.unwrap(), matching.unwrap());

                    // println!("l {low:?} o {overlap:?} h {high:?}");

                    [(c, low), (2 * c, overlap), (c, high)]
                        .into_iter()
                        .filter_map(|(c, r)| match r {
                            Some(x) => Some((c, x)),
                            None => None,
                        })
                        .collect_vec()
                })
                .filter(|(_, r)| !r.is_empty())
                .collect_vec();
        }

        final_ranges = dedupe_ranges(&final_ranges);

        // println!("after : {final_ranges:?}");
    }

    /*

    let mut part2 = HashSet::new();
    part2.insert(2026);
    for (i, &instr) in instrs.iter().enumerate().rev() {
        if instr.check.is_none() && instr.condition.is_none() {
            part2 = part2
                .into_iter()
                .map(|p| apply_backwards(instr, p))
                .collect();
        } else {
            let check = instr.check.unwrap();
            let cond = instr.condition.unwrap();

            part2 = part2
                .into_iter()
                .flat_map(|p| {
                    let candidate = apply_backwards(instr, p);
                    // println!("i={instr:?} p={p}, cand={candidate}");
                    let mut next = vec![];
                    if matches_condition(check, cond, candidate) {
                        next.push(candidate);
                    }
                    if !matches_condition(check, cond, p) {
                        // p only survives if it doesn't make the check
                        next.push(p);
                    }
                    next
                })
                .collect();
        }

        println!("---");
        println!("{instr:?}");
        println!("{:?}", max_ranges[i]);
        println!("{:?}", part2.iter().sorted().collect_vec());
    }

    //

    */

    let part2 = final_ranges
        .iter()
        .filter(|(_, r)| r.contains(2026))
        .map(|(c, _)| c)
        .sum();

    (part1, part2)
}

fn dedupe_ranges(rs: &[(u64, Range)]) -> Vec<(u64, Range)> {
    let mut result = HashMap::new();
    for (c, r) in rs {
        match result.entry(r) {
            Entry::Occupied(mut o) => {
                o.insert(o.get() + c);
            }
            Entry::Vacant(v) => {
                v.insert(*c);
            }
        }
    }
    result.into_iter().map(|(r, c)| (c, *r)).collect_vec()
}

fn apply_backwards_to_range(clipping_range: Range, instr: &Instr) -> Range {
    if instr.acc == '+' {
        clipping_range.shift(-instr.shift)
    } else {
        clipping_range.mul(-1).shift(instr.shift)
    }
}

fn apply_to_range(clipping_range: Range, instr: &Instr) -> Range {
    if instr.acc == '+' {
        clipping_range.shift(instr.shift)
    } else {
        clipping_range.mul(-1).shift(instr.shift)
    }
}

fn matches_condition(check: i64, cond: char, x: i64) -> bool {
    cond == '<' && x < check || cond == '>' && x > check
}

fn apply_backwards(instr: Instr, p: i64) -> i64 {
    if instr.acc == '+' {
        p - instr.shift
    } else {
        instr.shift - p
    }
}

fn apply(acc: i64, instr: Instr) -> i64 {
    if instr.acc == '+' {
        acc + instr.shift
    } else {
        instr.shift - acc
    }
}

#[derive(Eq, PartialEq, Clone, Copy, Constructor)]
struct Instr {
    acc: char, // + or -
    shift: i64,
    condition: Option<char>, // < or >
    check: Option<i64>,
}

impl Debug for Instr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} {}acc", self.shift, self.acc)?;
        if self.condition.is_some() {
            write!(f, " if {} {}", self.condition.unwrap(), self.check.unwrap())?;
        }
        Ok(())
    }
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
    assert_eq!(part2, 40);
}

#[test]
fn test2() {
    let input = r###"
acc = acc + -1
"###;
    let (_, part2) = solve_for(input);

    // only one value (2027)
    assert_eq!(part2, 1);
}
#[test]
fn test3() {
    let input = r###"
acc = acc + -1 if acc > 2026
"###;
    let (_, part2) = solve_for(input);

    // 2026, 2027
    assert_eq!(part2, 2);
}
#[test]
fn test4() {
    let input = r###"
acc = acc + -1 if acc > 2028
"###;
    let (_, part2) = solve_for(input);

    // only 2026: subtracting 1 from 2028 couldn't reach the target
    assert_eq!(part2, 1);
}

#[test]
fn test5() {
    let input = r###"
acc = 0 - acc
"###;
    let (_, part2) = solve_for(input);

    // only -2026
    assert_eq!(part2, 1);
}

#[test]
fn test6() {
    let input = r###"
acc = 0 - acc if acc < -2026
"###;
    let (_, part2) = solve_for(input);

    // acc would have to be -2027 or lower so can't negate
    assert_eq!(part2, 1);
}

#[test]
fn test7() {
    let input = r###"
acc = 0 - acc if acc < -2025
"###;
    let (_, part2) = solve_for(input);

    assert_eq!(part2, 2);
}

#[test]
fn test5b() {
    let input = r###"
acc = 2026 - acc
"###;
    let (_, part2) = solve_for(input);

    // only 0
    assert_eq!(part2, 1);
}

#[test]
fn test6b() {
    let input = r###"
acc = 2026 - acc if acc > 1
"###;
    let (_, part2) = solve_for(input);

    // 0 doesn't work because it fails the condition, and 2026 doesn't work because it does hit the condition
    assert_eq!(part2, 0);
}

#[test]
fn test7b() {
    let input = r###"
acc = 2026 - acc if acc < 1
"###;
    let (_, part2) = solve_for(input);

    // 0 and 2026
    assert_eq!(part2, 2);
}
