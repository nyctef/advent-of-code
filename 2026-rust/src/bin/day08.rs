use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 8)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (String, String) {
    let (l1, l2, l3) = input.trim().lines().collect_tuple().unwrap();
    let (_, seed) = l1.split_once(": ").unwrap();
    let start: usize = l2.split_once(": ").unwrap().1.parse().unwrap();
    let size: usize = l3.split_once(": ").unwrap().1.parse().unwrap();

    let mut chars = vec![];
    for i in start..start + size {
        // println!("checking char {i}");
        chars.push(resolve(seed, i));
    }
    let part1 = chars.iter().collect::<String>();

    let mut chars = vec![];
    let start = 100000000000000 + start;
    for i in start..start + size {
        // println!("checking char {i}");
        chars.push(resolve(seed, i));
    }
    let part2 = chars.iter().collect::<String>();
    (part1, part2)
}

fn resolve(seed: &str, nth_letter: usize) -> char {
    // convert from nth letter to 0-based index
    let i = nth_letter - 1;

    if i < seed.len() {
        return seed.chars().nth(i).unwrap();
    }

    // in each step of the algorithm we add 1, then 2, then 3 etc
    // letters to the end of the string. The resulting string length
    // matches the "triangle numbers". So if we can work out which
    // triangle number the requested letter maps to, we can figure
    // out where this number got copied from. We then recurse as
    // necessary, and we can stop (above) if we hit a known letter
    // from the original seed.

    let offset = nth_letter - seed.len();
    // https://math.stackexchange.com/a/2041993 given a number near
    // the Nth triangle number, figure out N
    let n = ((((offset as f64) * 2.0) + 0.25).sqrt() - 0.5).ceil() as usize;
    // then calculate the actual triangle number from N to see which
    // character in that group of copied chars we care about
    let tri = n * (n + 1) / 2;
    // tbh I'm not sure about all the positive vs negative and
    // off-by-one factors in this method, but I TDD'd it until
    // it worked ^^;;
    let in_tri = offset as i64 - tri as i64;
    let next = (n as i64 - in_tri) as usize;

    // println!();
    // dbg!(i, offset, phase, tri, in_tri, next);
    resolve(seed, next)
}

#[test]
fn test_example1() {
    let input = r###"
Seed: abcde
Password start: 60
Password length: 8
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, "dceacbed");
    assert_eq!(part2, "edebcaac");
}

#[test]
fn test1() {
    let input = r###"
Seed: abcde
Password start: 6
Password length: 1
"###;
    let (part1, _) = solve_for(input);

    assert_eq!(part1, "a");
}

#[test]
fn test2() {
    let input = r###"
Seed: abcde
Password start: 6
Password length: 3
"###;
    let (part1, _) = solve_for(input);

    assert_eq!(part1, "acb");
}
