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
    let grid = CharGrid::from_string(input);
    let range = usize::min(grid.width(), grid.height()) as isize;
    let mut part1: u64 = 0;
    for (start_pos, c) in grid.enumerate_chars_rc() {
        if c != '#' { continue; }
        let mut dist = 1;
        loop {
            let right = start_pos + RCDirection::new(0, dist);
            let bottom = start_pos + RCDirection::new(dist, 0);
            let bottom_right = start_pos + RCDirection::new(dist, dist);

            let (a, b, c) = (grid.index_opt(right), grid.index_opt(bottom), grid.index_opt(bottom_right));
            if let (Some(x), Some(y), Some(z)) = (a, b, c) {
                if x == '#' && y == '#' && z == '#' {
                    part1 += 1;
                }
            }

            dist += 1;
            if dist > range {
                break;
            }
        }
    }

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

    assert_eq!(part1, 1);
    assert_eq!(part2, 0);
    Ok(())
}

