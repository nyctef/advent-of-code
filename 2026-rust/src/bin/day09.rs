use std::collections::{HashSet, VecDeque};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use imageproc::drawing;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 9)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, u64) {
    let mut part1 = 0;
    let mut part2 = 0;

    let mut grid = CharGrid::from_string(input);

    // maybe hashset instead?
    let mut dirty: VecDeque<CharGridIndexRC> = grid.enumerate_chars_rc().map(|(p, _)| p).collect();

    while let Some(n) = dirty.pop_front() {
        let c = if let Some(c) = grid.index_opt(n) {
            c
        } else {
            continue;
        };
        if c != '.' {
            continue;
        }

        let nleft = n + RCDirection::left();
        let nright = n + RCDirection::right();
        let nup = n + RCDirection::up();
        let ndown = n + RCDirection::down();
        let cleft = grid.index_opt(nleft).unwrap_or('#');
        let cright = grid.index_opt(nright).unwrap_or('#');
        let cabove = grid.index_opt(nup).unwrap_or('#');
        let cbelow = grid.index_opt(ndown).unwrap_or('#');

        let possible_connections = [
            could_connect_when_on_left(cleft),
            could_connect_when_on_right(cright),
            could_connect_when_above(cabove),
            could_connect_when_below(cbelow),
        ]
        .iter()
        .filter(|&&c| c)
        .count();

        println!(
            "n={n} c={c} nl={nleft} nr={nright} nu={nup} nd={ndown} cl={cleft} cr={cright} cu={cabove} cd={cbelow} possible_conns={possible_connections}"
        );

        if possible_connections >= 3 {
            // not enough info yet
            continue;
        }

        let mut resolved = None;

        if could_connect_when_on_left(cleft) && could_connect_when_above(cabove) {
            resolved = Some('J')
        } else if could_connect_when_on_left(cleft) && could_connect_when_on_right(cright) {
            resolved = Some('-')
        } else if could_connect_when_on_left(cleft) && could_connect_when_below(cbelow) {
            resolved = Some('7')
        } else if could_connect_when_above(cabove) && could_connect_when_on_right(cright) {
            resolved = Some('L')
        } else if could_connect_when_above(cabove) && could_connect_when_on_right(cbelow) {
            resolved = Some('|')
        } else if could_connect_when_on_right(cright) && could_connect_when_below(cbelow) {
            resolved = Some('F')
        } else {
            println!("{:?}", grid);
            panic!("not sure about this connection")
        }

        if let Some(r) = resolved {
            // grid[n] = r; // TODO: implement IndexMut?
            println!(" => setting {n} to {r}");
            grid.set_index_rc(n, r);

            for x in [nleft, nright, nup, ndown].into_iter() {
                dirty.push_back(x);
            }
        }
    }

    println!("{:?}", grid);

    (part1, part2)
}

fn could_connect_when_on_left(c: char) -> bool {
    // ie, if char `c` was to the left of the char we're currently inspecting
    match c {
        '#' => false,
        '|' => false,
        '-' => true,
        'F' => true,
        '7' => false,
        'L' => true,
        'J' => false,
        // assuming we only have max two of these around the
        // point we're checking, we expect dots to turn into connections
        '.' => true,
        _ => panic!(),
    }
}

fn could_connect_when_on_right(c: char) -> bool {
    match c {
        '#' => false,
        '|' => false,
        '-' => true,
        'F' => false,
        '7' => true,
        'L' => false,
        'J' => true,
        '.' => true,
        _ => panic!(),
    }
}

fn could_connect_when_above(c: char) -> bool {
    match c {
        '#' => false,
        '|' => true,
        '-' => false,
        'F' => true,
        '7' => true,
        'L' => false,
        'J' => false,
        '.' => true,
        _ => panic!(),
    }
}
fn could_connect_when_below(c: char) -> bool {
    match c {
        '#' => false,
        '|' => true,
        '-' => false,
        'F' => false,
        '7' => false,
        'L' => true,
        'J' => true,
        '.' => true,
        _ => panic!(),
    }
}

#[test]
fn test_example1() {
    let input = r###"
...#..
......
F...F.
L..7..
......
...#..
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 290521);
    assert_eq!(part2, 0);
}
