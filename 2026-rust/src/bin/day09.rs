use std::{
    collections::{HashSet, VecDeque},
    ops::ControlFlow,
};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use imageproc::{drawing, point};
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 9)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (usize, usize) {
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
            connects_when_on_left(cleft),
            connects_when_above(cabove),
            connects_when_on_right(cright),
            connects_when_below(cbelow),
        ];

        // println!(
        //     "n={n} c={c} nl={nleft} nr={nright} nu={nup} nd={ndown} cl={cleft} cr={cright} cu={cabove} cd={cbelow} pc={possible_connections:?}"
        // );

        let resolved = resolve(possible_connections).expect("part 1 is unambiguous");

        if let Some(r) = resolved {
            // grid[n] = r; // TODO: implement IndexMut?
            // println!(" => setting {n} to {r}");
            grid.set_index_rc(n, r);

            for x in [nleft, nright, nup, ndown].into_iter() {
                dirty.push_back(x);
            }
        }
    }

    let part1 = score_grid(&grid);

    pretty_print_grid(&grid);

    let mut pos = CharGridIndexRC::zero();
    let mut dir = RCDirection::left();

    'next: while pos != CharGridIndexRC::new(0, 1) {
        let c = grid[pos];
        // println!();
        // println!("pos={pos} dir={dir} c={c}");

        // pretty_print_grid(&grid);
        match c {
            '.' => {
                // prefer turning right to fill space and avoid the path crossing itself
                let prev_dir = dir;
                let prev_pos = pos;
                // println!("to_right={to_right} right_c={right_c} right_open={right_open}");

                let to_right = dir.clockwise();
                let ahead = dir;
                let to_left = dir.counterclockwise();

                let choices = [to_right, ahead, to_left];
                let sorted = choices
                    .into_iter()
                    .map(|dir| (dir, pos + dir))
                    .sorted_by(|(_, a_pos), (_, b_pos)| {
                        Ord::cmp(&(a_pos.col, a_pos.row), &(b_pos.col, b_pos.row))
                    })
                    .collect_vec();

                for &(next_dir, next_pos) in &sorted {
                    if could_connect_from_dir(grid.index_opt(next_pos).unwrap_or('#'), next_dir)
                        .unwrap_or(false)
                    {
                        // if we're forced to go that way, then
                        dir = next_dir;
                        pos = next_pos;
                        grid.set_index_rc(prev_pos, get_char(prev_dir, dir));
                        continue 'next;
                    }
                }

                for &(next_dir, next_pos) in &sorted {
                    if could_connect_from_dir(grid.index_opt(next_pos).unwrap_or('#'), next_dir)
                        .unwrap_or(true)
                    {
                        // otherwise try to stay left (?) (because of sorted)
                        dir = next_dir;
                        pos = next_pos;
                        grid.set_index_rc(prev_pos, get_char(prev_dir, dir));
                        continue 'next;
                    }
                }
                // if could_connect_from_dir(grid.index_opt(pos + to_right).unwrap_or('#'), to_right) {
                //     dir = to_right;
                //     pos = pos + to_right;
                // } else if could_connect_from_dir(grid.index_opt(pos + ahead).unwrap_or('#'), ahead)
                // {
                //     dir = ahead;
                //     pos = pos + ahead;
                // } else if could_connect_from_dir(
                //     grid.index_opt(pos + to_left).unwrap_or('#'),
                //     to_left,
                // ) {
                //     dir = to_left;
                //     pos = pos + to_left;
                // }
            }
            '|' => {
                assert!(dir == RCDirection::down() || dir == RCDirection::up());
                pos = pos + dir;
            }
            '-' => {
                assert!(dir == RCDirection::left() || dir == RCDirection::right());
                pos = pos + dir;
            }
            'L' => {
                if dir == RCDirection::down() {
                    dir = RCDirection::right();
                } else if dir == RCDirection::left() {
                    dir = RCDirection::up();
                } else {
                    panic!();
                }
                pos = pos + dir;
            }
            'F' => {
                if dir == RCDirection::up() {
                    dir = RCDirection::right();
                } else if dir == RCDirection::left() {
                    dir = RCDirection::down();
                } else {
                    panic!("F at {pos} with {dir}");
                }
                pos = pos + dir;
            }
            'J' => {
                if dir == RCDirection::down() {
                    dir = RCDirection::left();
                } else if dir == RCDirection::right() {
                    dir = RCDirection::up();
                } else {
                    panic!();
                }
                pos = pos + dir;
            }
            '7' => {
                if dir == RCDirection::right() {
                    dir = RCDirection::down();
                } else if dir == RCDirection::up() {
                    dir = RCDirection::left();
                } else {
                    panic!();
                }
                pos = pos + dir;
            }
            _ => panic!(),
        }
    }

    pretty_print_grid(&grid);

    let part2 = score_grid(&grid);
    (part1, part2)
}

fn get_char(prev_dir: RCDirection, dir: RCDirection) -> char {
    if prev_dir == dir {
        if prev_dir == RCDirection::left() || prev_dir == RCDirection::right() {
            return '-';
        }
        if prev_dir == RCDirection::up() || prev_dir == RCDirection::down() {
            return '|';
        }
        panic!()
    }

    if prev_dir == RCDirection::right() && dir == RCDirection::up()
        || prev_dir == RCDirection::down() && dir == RCDirection::left()
    {
        return 'J';
    }
    if prev_dir == RCDirection::up() && dir == RCDirection::right()
        || prev_dir == RCDirection::left() && dir == RCDirection::down()
    {
        return 'F';
    }
    if prev_dir == RCDirection::down() && dir == RCDirection::right()
        || prev_dir == RCDirection::left() && dir == RCDirection::up()
    {
        return 'L';
    }
    if prev_dir == RCDirection::right() && dir == RCDirection::down()
        || prev_dir == RCDirection::up() && dir == RCDirection::left()
    {
        return '7';
    }

    panic!()
}

fn pretty_print_grid(grid: &CharGrid) {
    println!(
        "{}",
        format!("{:?}", *grid)
            .replace("|", "┃")
            .replace("-", "━")
            .replace("F", "┏")
            .replace("7", "┓")
            .replace("L", "┗")
            .replace("J", "┛")
    );
}

/// Ok(Some) -> unambiguous result
/// Ok(None) -> still ambiguous, needs a guess
/// Err -> contradiction, needs backtracking
fn resolve(possible_connections: [Option<bool>; 4]) -> Result<Option<char>, String> {
    let count_somes = possible_connections
        .iter()
        .filter(|pc| pc.is_some())
        .count();
    if count_somes == 1 {
        // not enough info
        return Ok(None);
    }
    let mut resolved = None;
    if count_somes == 2
        // (and they're both true or both false)
        && possible_connections
            .iter()
            .filter_map(|&pc| pc)
            .dedup()
            .count()
            == 1
    {
        resolved = resolve_unambiguous(possible_connections);
    }
    if count_somes == 3 {
        let trues = possible_connections
            .iter()
            .filter(|&&pc| pc == Some(true))
            .count();
        let falses = possible_connections
            .iter()
            .filter(|&&pc| pc == Some(false))
            .count();

        if !((trues == 1) && (falses == 2) || (trues == 2) && (falses == 1)) {
            return Err(format!("three known but inconsistent"));
        }
        resolved = resolve_unambiguous(possible_connections);
    }
    if count_somes == 4 {
        let trues = possible_connections
            .iter()
            .filter(|&&pc| pc == Some(true))
            .count();
        let falses = possible_connections
            .iter()
            .filter(|&&pc| pc == Some(false))
            .count();

        if !((trues == 2) && (falses == 2)) {
            return Err(format!("four known but inconsistent"));
        }
        resolved = resolve_unambiguous(possible_connections);
    }
    Ok(resolved)
}

fn score_grid(grid: &CharGrid) -> usize {
    let mut total = 0;
    for (p, c) in grid.enumerate_chars_rc() {
        let score = match c {
            '|' => 2,
            '-' => 3,
            'F' => 5,
            '7' => 7,
            'L' => 11,
            'J' => 13,
            _ => 0,
        };

        let pos_factor = 1 + p.row + (1000 * p.col);
        // println!(
        //     "p={p} c={c} score={score} pos_factor={pos_factor} total={}",
        //     score * pos_factor
        // );
        total += score * pos_factor;
    }
    total
}

fn resolve_unambiguous(possible_connections: [Option<bool>; 4]) -> Option<char> {
    Some(match possible_connections {
        // left, up, right, down
        [Some(true), Some(true), _, _] => 'J',
        [_, Some(true), Some(true), _] => 'L',
        [_, _, Some(true), Some(true)] => 'F',
        [Some(true), _, _, Some(true)] => '7',
        [Some(true), _, Some(true), _] => '-',
        [_, Some(true), _, Some(true)] => '|',
        // and if all the known entries are blockages, we
        // must have the opposite connection
        [Some(false), Some(false), _, _] => 'F',
        [_, Some(false), Some(false), _] => '7',
        [_, _, Some(false), Some(false)] => 'J',
        [Some(false), _, _, Some(false)] => 'L',
        [Some(false), _, Some(false), _] => '|',
        [_, Some(false), _, Some(false)] => '-',
        _ => panic!(),
    })
}

fn could_connect_from_dir(c: char, dir: RCDirection) -> Option<bool> {
    // treat . as connectable for this purpose
    if dir == RCDirection::up() {
        return connects_when_above(c);
    }
    if dir == RCDirection::down() {
        return connects_when_below(c);
    }
    if dir == RCDirection::left() {
        return connects_when_on_left(c);
    }
    if dir == RCDirection::right() {
        return connects_when_on_right(c);
    }

    panic!()
}

fn connects_when_on_left(c: char) -> Option<bool> {
    // ie, if char `c` was to the left of the char we're currently inspecting
    match c {
        '#' => Some(false),
        '|' => Some(false),
        '-' => Some(true),
        'F' => Some(true),
        '7' => Some(false),
        'L' => Some(true),
        'J' => Some(false),
        '.' => None,
        _ => panic!(),
    }
}

fn connects_when_on_right(c: char) -> Option<bool> {
    match c {
        '#' => Some(false),
        '|' => Some(false),
        '-' => Some(true),
        'F' => Some(false),
        '7' => Some(true),
        'L' => Some(false),
        'J' => Some(true),
        '.' => None,
        _ => panic!(),
    }
}

fn connects_when_above(c: char) -> Option<bool> {
    match c {
        '#' => Some(false),
        '|' => Some(true),
        '-' => Some(false),
        'F' => Some(true),
        '7' => Some(true),
        'L' => Some(false),
        'J' => Some(false),
        '.' => None,
        _ => panic!(),
    }
}
fn connects_when_below(c: char) -> Option<bool> {
    match c {
        '#' => Some(false),
        '|' => Some(true),
        '-' => Some(false),
        'F' => Some(false),
        '7' => Some(false),
        'L' => Some(true),
        'J' => Some(true),
        '.' => None,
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
    assert_eq!(part2, 662985);
}

#[test]
fn test_example2() {
    let input = r###"
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
"###;
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 1853455);
    assert_eq!(part2, 2663193);
}
