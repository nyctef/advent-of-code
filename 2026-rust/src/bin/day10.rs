use std::collections::{HashMap, VecDeque};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 10)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, u64) {
    let mut part1 = 1;
    let mut part2 = 0;

    let grids = input.trim().split("\n\n").map(|i| CharGrid::from_string(i));

    for grid in grids {
        let mut goal_dists = HashMap::new();
        let shelters = grid.find_chars('S');
        let mut q = VecDeque::new();
        for shelter in shelters {
            q.push_back((shelter, 0));
        }
        while let Some((pos, dist)) = q.pop_front() {
            if goal_dists.contains_key(&pos) {
                continue;
            }

            // todo: probably use entry api to avoid double lookup
            goal_dists.insert(pos, dist);

            for (next, next_c) in grid.enumerate_4_neighbors(pos) {
                if next_c == '#' {
                    continue;
                }
                q.push_back((next, dist + 1));
            }
        }

        let robots = grid.find_chars('@');
        let mut total = 0;
        for robot in robots {
            // println!("robot={robot} dist={}", goal_dists[&robot]);
            total += goal_dists[&robot];
        }
        part1 *= total;
    }

    (part1, part2)
}

#[test]
fn test_example1() {
    let input = r###"
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 48384);
    assert_eq!(part2, 0);
}
