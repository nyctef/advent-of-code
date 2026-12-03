use aoc_2026::util::*;
use color_eyre::eyre::Result;
use regex::Regex;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 3)?;

    let (part1, part2) = solve_for(&input)?;

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> Result<(u64, u64)> {
    let input = input.trim();

    let mut part1: u64 = 0;
    let mut part2: u64 = 0;
    Ok((part1, part2))
}

#[test]
fn test_example1() -> Result<()> {
    let input = r###"
#...#
.....
.....
.....
#...#
"###;
    let (part1, part2) = solve_for(input)?;

    assert_eq!(part1, 161);
    assert_eq!(part2, 161);
    Ok(())
}

#[test]
fn test_example2() -> Result<()> {
    let input = r###"
xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))
"###;
    let (part1, part2) = solve_for(input)?;

    assert_eq!(part1, 161);
    assert_eq!(part2, 48);
    Ok(())
}
