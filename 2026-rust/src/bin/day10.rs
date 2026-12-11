use std::collections::{HashMap, VecDeque, hash_map::Entry};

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
    let mut part2 = 1;

    let grids = input.trim().split("\n\n").map(CharGrid::from_string);

    for grid in grids {
        let mut goal_dists = HashMap::new();
        let shelters = grid.find_chars('S').collect_vec();
        let mut q = VecDeque::new();
        for &shelter in &shelters {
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

        let robots = grid.find_chars('@').collect_vec();
        let mut p1 = 0;
        for &robot in &robots {
            // println!("robot={robot} dist={}", goal_dists[&robot]);
            p1 += goal_dists[&robot];
        }
        part1 *= p1;

        let mut best = u64::MAX;
        let mut bests: HashMap<Vec<CharGridIndexRC>, u64> = HashMap::new();
        let mut q = VecDeque::new();
        let mut log_count = 0;
        let mut log;
        q.push_front((robots.clone(), 0));
        while let Some((rs, cost)) = q.pop_front() {
            log_count += 1;
            log = log_count % 1_000_000 == 0;

            let r_goal_dists = rs.iter().map(|r| goal_dists[r]).collect_vec();

            if log {
                println!("rs={rs:?} cost={cost} dists={r_goal_dists:?}");
            }

            if r_goal_dists.iter().all(|&d| d == 0) && cost < best {
                // reached the target with an improved time
                best = cost;
                continue;
            }

            let best_case_remaining = r_goal_dists.iter().max().unwrap();
            if cost + best_case_remaining >= best {
                // in the best possible case, we still need to move at least one
                // robot its shortest path to the shelter, so if we can't even
                // beat our time that way, then abandon this search.
                continue;
            }

            let best_at_this_pos = bests.entry(rs.clone());
            match best_at_this_pos {
                Entry::Occupied(mut o) => {
                    if *o.get() <= cost {
                        // we've been in this exact state already
                        continue;
                    } else {
                        // we've found a shorter path to this state
                        o.insert(cost);
                    }
                }
                Entry::Vacant(v) => {
                    // this is our first time in this state: record its cost
                    v.insert(cost);
                }
            }

            let mut candidates = vec![];
            for next_instr in RCDirection::four() {
                let next_rs = rs
                    .iter()
                    .map(|&r| {
                        let np = r + next_instr;
                        if grid[np] == '#' { r } else { np }
                    })
                    .collect_vec();

                if next_rs == rs {
                    // no robot managed to move
                    continue;
                }

                candidates.push(next_rs);
            }
            fn score_candidate(
                rs: &[CharGridIndexRC],
                goal_dists: &HashMap<CharGridIndexRC, u64>,
            ) -> i64 {
                // we need a heuristic to get to the goal quickly. this lets
                // us find an upper bound so we can start eliminating worse
                // paths as fast as possible.
                //
                // first priority: get the furthest robot as close as possible
                let max = rs.iter().map(|r| goal_dists[r] as i64).max().unwrap();
                // second priority: minimize total distance to the shelters
                let sum = rs.iter().map(|r| goal_dists[r] as i64).sum::<i64>();
                // tie-breaker: move down and to the right
                let rows = rs.iter().map(|r| r.row as i64).sum::<i64>();
                let cols = rs.iter().map(|r| r.col as i64).sum::<i64>();

                max * 200 + sum * 100 - rows - cols
            }
            candidates.sort_by_key(|c| score_candidate(c, &goal_dists));

            if log {
                println!(
                    "candidates= {:?}",
                    candidates
                        .iter()
                        .map(|c| (c, score_candidate(c, &goal_dists)))
                        .collect_vec()
                );
            }

            // smallest cost candidate is first in the list, so we want to reverse so that we call push_front last on it
            for candidate in candidates.into_iter().rev() {
                q.push_front((candidate, cost + 1));
            }
        }

        part2 *= best;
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
    assert_eq!(part2, 21 * 16 * 34);
}
