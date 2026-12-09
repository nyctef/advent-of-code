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
    println!(
        "{}",
        format!("{:?}", grid)
            .replace("|", "┃")
            .replace("-", "━")
            .replace("F", "┏")
            .replace("7", "┓")
            .replace("L", "┗")
            .replace("J", "┛")
    );
    panic!();

    let part1 = score_grid(&grid);

    'next_damaged_area: while let Some(p) = grid
        .clone() // TODO
        .enumerate_chars_rc()
        .filter_map(|(p, c)| if c == '.' { Some(p) } else { None })
        .next()
    {
        // find connecting dots
        let mut dots: HashSet<CharGridIndexRC> = HashSet::new();
        let mut q = VecDeque::new();
        q.push_back(p);
        while let Some(n) = q.pop_front() {
            if !dots.insert(n) {
                continue;
            }
            for (np, nc) in grid.enumerate_4_neighbors(n) {
                if nc == '.' {
                    q.push_back(np);
                }
            }
        }

        println!("found damaged area: p={} len={}", p, dots.len());
        println!("{:?}", grid);

        // this is really inefficient, but the alternatives are probably:
        // - mutating the grid directly, harder to get right
        // - maintaining an overlay over the grid points we care about, more boilerplate
        // although those might be worth looking into later
        let mut seen: HashSet<CharGrid> = HashSet::new();
        let mut q = VecDeque::new();
        // state: current grid, remaining list of dots
        q.push_back((grid.clone(), dots.iter().copied().collect_vec()));
        while let Some((g, ds)) = q.pop_front() {
            if !seen.insert(g.clone()) {
                continue;
            }

            if has_loops_2(&g, dots.iter().copied().collect_vec()) {
                // invalid: the patched area must form a single line as part of the overall loop
                println!("rejecting loops:\n{g:?}");
                continue;
            }

            if ds.is_empty() {
                // update the main grid with this patched area
                grid = g.clone();
                continue 'next_damaged_area;
            }

            let mut ds = ds.clone();
            let next_p = ds.pop().unwrap();

            let nleft = next_p + RCDirection::left();
            let nright = next_p + RCDirection::right();
            let nup = next_p + RCDirection::up();
            let ndown = next_p + RCDirection::down();
            let cleft = g.index_opt(nleft).unwrap_or('#');
            let cright = g.index_opt(nright).unwrap_or('#');
            let cabove = g.index_opt(nup).unwrap_or('#');
            let cbelow = g.index_opt(ndown).unwrap_or('#');

            let possible_connections = [
                connects_when_on_left(cleft),
                connects_when_above(cabove),
                connects_when_on_right(cright),
                connects_when_below(cbelow),
            ];

            let try_resolve = resolve(possible_connections);

            // println!(
            //     "next_p={next_p} pc={possible_connections:?} try={try_resolve:?} ds={}",
            //     ds.iter().map(|d| d.to_string()).join("|")
            // );

            match try_resolve {
                Ok(Some(c)) => {
                    let mut next_grid = g.clone();
                    next_grid.set_index_rc(next_p, c);
                    // println!("  locking in next_p={next_p} = {c}");
                    q.push_front((next_grid, ds));
                }
                Ok(None) => {
                    for guess in ['L', 'J', 'F', '7', '|', '-'] {
                        // TODO: is this the right validity check?

                        if let Some(x) = connects_when_on_left(cleft)
                            && let Some(y) = connects_when_on_right(guess)
                            && x != y
                        {
                            continue;
                        }
                        if let Some(x) = connects_when_on_right(cright)
                            && let Some(y) = connects_when_on_left(guess)
                            && x != y
                        {
                            continue;
                        }
                        if let Some(x) = connects_when_above(cabove)
                            && let Some(y) = connects_when_below(guess)
                            && x != y
                        {
                            continue;
                        }
                        if let Some(x) = connects_when_below(cbelow)
                            && let Some(y) = connects_when_above(guess)
                            && x != y
                        {
                            continue;
                        }

                        let mut next_grid = g.clone();
                        next_grid.set_index_rc(next_p, guess);
                        // println!("  guessing {next_p} = {guess}");
                        // println!("{next_grid:?}");
                        q.push_front((next_grid, ds.clone()));
                    }
                }
                Err(_) => {
                    // println!("  backtracking");
                    // current is invalid, so do nothing and let something else take the queue
                }
            }
        }
    }

    println!("{:?}", grid);
    let part2 = score_grid(&grid);
    (part1, part2)
}

fn has_loops_2(g: &CharGrid, points_to_check: Vec<CharGridIndexRC>) -> bool {
    let points_to_check = points_to_check
        .into_iter()
        .filter(|&p| g[p] != '.')
        .collect_vec();

    for &start in &points_to_check {
        let mut seen = HashSet::new();
        let mut q = VecDeque::new();
        // (current, parent)
        q.push_back((start, start));
        // println!("checking {start}");

        while let Some((current, parent)) = q.pop_front() {
            if !seen.insert(current) {
                return true;
            }
            let down = current + RCDirection::down();
            let up = current + RCDirection::up();
            let right = current + RCDirection::right();
            let left = current + RCDirection::left();

            let c = g[current];

            if down != parent
                && connects_when_above(c) == Some(true)
                && points_to_check.contains(&down)
            {
                q.push_front((down, current));
            }

            if up != parent && connects_when_below(c) == Some(true) && points_to_check.contains(&up)
            {
                q.push_front((up, current));
            }

            if left != parent
                && connects_when_on_right(c) == Some(true)
                && points_to_check.contains(&left)
            {
                q.push_front((left, current));
            }

            if right != parent
                && connects_when_on_left(c) == Some(true)
                && points_to_check.contains(&right)
            {
                q.push_front((right, current));
            }
        }
    }

    return false;
}

fn has_loops(g: &CharGrid, points_to_check: Vec<CharGridIndexRC>) -> bool {
    let points_to_check = points_to_check
        .into_iter()
        .filter(|&p| g[p] != '.')
        .collect_vec();

    // based on https://stackoverflow.com/a/27552637
    let mut temp_marks = HashSet::new();
    let mut perm_marks = HashSet::new();
    loop {
        let unmarked = points_to_check
            .iter()
            .filter(|&&p| !temp_marks.contains(&p) && !perm_marks.contains(&p))
            .next();
        if let Some(start) = unmarked {
            println!(
                "checking {} | temp: {} | perm: {}",
                start,
                &temp_marks
                    .iter()
                    .map(|p: &CharGridIndexRC| p.to_string())
                    .join(" "),
                &perm_marks
                    .iter()
                    .map(|p: &CharGridIndexRC| p.to_string())
                    .join(" ")
            );

            if has_loops_inner(
                g,
                &points_to_check,
                *start,
                &mut temp_marks,
                &mut perm_marks,
            ) {
                return true;
            }
        } else {
            break;
        }
    }
    false
}

fn has_loops_inner(
    g: &CharGrid,
    all_points: &Vec<CharGridIndexRC>,
    point_to_check: CharGridIndexRC,
    temp_marks: &mut HashSet<CharGridIndexRC>,
    perm_marks: &mut HashSet<CharGridIndexRC>,
) -> bool {
    if temp_marks.contains(&point_to_check) {
        println!(
            "dupe temp mark: {point_to_check} in {} (perm is {})",
            &temp_marks
                .iter()
                .map(|p: &CharGridIndexRC| p.to_string())
                .join(" "),
            &perm_marks
                .iter()
                .map(|p: &CharGridIndexRC| p.to_string())
                .join(" ")
        );
        return true;
    }

    if perm_marks.contains(&point_to_check) {
        return false; // so far as we know this is valid
    }

    temp_marks.insert(point_to_check);

    let c = g[point_to_check];

    let down = point_to_check + RCDirection::down();
    let up = point_to_check + RCDirection::up();
    let right = point_to_check + RCDirection::right();
    let left = point_to_check + RCDirection::left();
    if connects_when_above(c) == Some(true) && all_points.iter().contains(&(down)) {
        if has_loops_inner(g, all_points, down, temp_marks, perm_marks) {
            return true;
        }
    }

    if connects_when_below(c) == Some(true) && all_points.iter().contains(&(up)) {
        if has_loops_inner(g, all_points, up, temp_marks, perm_marks) {
            return true;
        }
    }

    if connects_when_on_left(c) == Some(true) && all_points.iter().contains(&(right)) {
        if has_loops_inner(g, all_points, right, temp_marks, perm_marks) {
            return true;
        }
    }

    if connects_when_on_right(c) == Some(true) && all_points.iter().contains(&(left)) {
        if has_loops_inner(g, all_points, left, temp_marks, perm_marks) {
            return true;
        }
    }

    perm_marks.insert(point_to_check);
    temp_marks.remove(&point_to_check);

    return false;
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

// #[test]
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
fn test2() {
    let input = r###"
F-7##
.....
.....
"###;
    let (part1, part2) = solve_for(input);
    assert_eq!(part1, 1234);
}
