use std::collections::{HashSet, VecDeque};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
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

    let p1_result = resolve_all(&mut grid);
    assert!(
        p1_result,
        "we don't make any guesses, so part 1 should never run into a contradiction"
    );

    let part1 = score_grid(&grid);

    pretty_print_grid(&grid);

    let areas = find_damaged_areas(&grid);

    let patches = areas
        .iter()
        .map(|a| find_local_patch_solutions(&grid, a))
        .collect_vec();

    let mut next_patch_sets = patches;

    loop {
        let mut patch_applied = false;
        let mut valid_patch_sets = vec![];

        for patch_set in next_patch_sets {
            println!("---");
            let mut valid_patches = vec![];
            for patch in patch_set {
                // println!("--------------- testing patch: ");
                // print_patch(&patch);
                let updated_grid = apply_patch(&grid, &patch);
                // pretty_print_grid(&updated_grid);

                let is_valid = check_validity(&updated_grid, false);

                if is_valid == Some(false) {
                    // println!("  with patch is invalid");
                    continue;
                } else {
                    // println!(" with patch is still maybe valid");
                    valid_patches.push(patch);
                }
            }
            valid_patch_sets.push(valid_patches);
        }

        assert!(valid_patch_sets.iter().all(|vps| vps.len() >= 1));

        next_patch_sets = vec![];
        for vps in valid_patch_sets {
            if vps.len() == 1 {
                println!("applying patch set");
                patch_applied = true;
                grid = apply_patch(&grid, &vps[0]);
            } else {
                next_patch_sets.push(vps);
            }
        }

        if !patch_applied {
            // no more easy patches, time for search
            break;
        }
    }

    println!("===========");
    println!("after applying patches: ");
    pretty_print_grid(&grid);

    // let mut seen = HashSet::new();
    let mut q = VecDeque::new();
    let mut log_count = 0;

    q.push_front(grid.clone());

    while let Some(mut n) = q.pop_front() {
        log_count += 1;
        if log_count % 10_000 == 0 {
            println!("len = {}", q.len());
        }
        // if !seen.insert(n.clone()) {
        //     continue;
        // }

        // println!("next grid:");
        // pretty_print_grid(&n);

        // first: try to resolve all unambiguous remaining choices

        let p2_result = resolve_all(&mut n);
        if !p2_result {
            // found a contradiction - backtrack
            continue;
        }

        // println!("after resolving unambig");
        // pretty_print_grid(&n);

        match check_validity(&n, false) {
            Some(valid) => {
                if valid {
                    println!("grid valid, completing");
                    grid = n;
                    break;
                } else {
                    // println!("grid invalid, stopping");
                    // definitely invalid, backtrack
                    continue;
                }
            }
            None => {}
        }

        let np = n
            .enumerate_chars_rc()
            .filter_map(|(p, c)| if c == '.' { Some(p) } else { None })
            .next()
            .unwrap();

        // println!("picking {np} as the next char to guess");

        let nleft = np + RCDirection::left();
        let nright = np + RCDirection::right();
        let nup = np + RCDirection::up();
        let ndown = np + RCDirection::down();
        let cleft = n.index_opt(nleft).unwrap_or('#');
        let cright = n.index_opt(nright).unwrap_or('#');
        let cabove = n.index_opt(nup).unwrap_or('#');
        let cbelow = n.index_opt(ndown).unwrap_or('#');

        let possible_connections = [
            connects_when_on_left(cleft),
            connects_when_above(cabove),
            connects_when_on_right(cright),
            connects_when_below(cbelow),
        ];

        'next_c: for next_c in ['|', '-', 'L', 'F', '7', 'J'] {
            let candidate_connections = [
                connects_when_on_right(next_c),
                connects_when_below(next_c),
                connects_when_on_left(next_c),
                connects_when_above(next_c),
            ];

            // println!(
            //     "    considering if {next_c} is valid here: {possible_connections:?} possible vs {candidate_connections:?} for the char"
            // );

            for (poss, cand) in possible_connections
                .iter()
                .zip(candidate_connections.iter())
            {
                if let Some(p) = poss
                    && let Some(c) = cand
                    && p != c
                {
                    // this probably isn't a valid choice (TODO: needs more thought)
                    continue 'next_c;
                }
            }

            let mut next_grid = n.clone();
            next_grid.set_index_rc(np, next_c);

            // println!("resulting grid after guess");
            // pretty_print_grid(&next_grid);
            // println!();
            // println!();
            q.push_front(next_grid);
        }
    }

    pretty_print_grid(&grid);

    let part2 = score_grid(&grid);
    (part1, part2)
}

fn apply_patch(grid: &CharGrid, patch: &[(CharGridIndexRC, char)]) -> CharGrid {
    let mut grid = grid.clone();
    for &(p, c) in patch {
        grid.set_index_rc(p, c);
    }
    grid
}

fn print_patch(patch: &[(CharGridIndexRC, char)]) {
    for (p, c) in patch {
        print!("{c} @ {p} , ");
    }
    println!();
}

fn find_local_patch_solutions(
    grid: &CharGrid,
    area_to_patch: &[CharGridIndexRC],
) -> Vec<Vec<(CharGridIndexRC, char)>> {
    // let mut seen = HashSet::new();
    let mut q = VecDeque::new();

    q.push_front(vec![]);

    let mut result: HashSet<_> = HashSet::new();

    let get_c = |pos: CharGridIndexRC, patch: &Vec<(CharGridIndexRC, char)>| {
        let from_patch = patch
            .iter()
            .filter_map(|&(pp, pc)| if pp == pos { Some(pc) } else { None })
            .next();

        from_patch.unwrap_or(grid.index_opt(pos).unwrap_or('#'))
    };

    while let Some(n) = q.pop_front() {
        // first: try to resolve all unambiguous remaining choices
        // let p2_result = resolve_all(&mut n);
        // if !p2_result {
        //     // found a contradiction - backtrack
        //     continue;
        // }

        // println!("after resolving unambig");
        // pretty_print_grid(&n);

        // match check_validity(&n) {
        //     Some(valid) => {
        //         if valid {
        //             println!("grid valid, completing");
        //             grid = n;
        //             break;
        //         } else {
        //             // println!("grid invalid, stopping");
        //             // definitely invalid, backtrack
        //             continue;
        //         }
        //     }
        //     None => {}
        // }

        if n.len() == area_to_patch.len() {
            // this is a complete patch
            result.insert(n);
            continue;
        }

        let np = area_to_patch[n.len()];

        // println!("picking {np} as the next char to guess");

        let nleft = np + RCDirection::left();
        let nright = np + RCDirection::right();
        let nup = np + RCDirection::up();
        let ndown = np + RCDirection::down();
        let cleft = get_c(nleft, &n);
        let cright = get_c(nright, &n);
        let cabove = get_c(nup, &n);
        let cbelow = get_c(ndown, &n);

        let possible_connections = [
            connects_when_on_left(cleft),
            connects_when_above(cabove),
            connects_when_on_right(cright),
            connects_when_below(cbelow),
        ];

        'next_c: for next_c in ['|', '-', 'L', 'F', '7', 'J'] {
            let candidate_connections = [
                connects_when_on_right(next_c),
                connects_when_below(next_c),
                connects_when_on_left(next_c),
                connects_when_above(next_c),
            ];

            // println!(
            //     "    considering if {next_c} is valid here: {possible_connections:?} possible vs {candidate_connections:?} for the char"
            // );

            for (poss, cand) in possible_connections
                .iter()
                .zip(candidate_connections.iter())
            {
                if let Some(p) = poss
                    && let Some(c) = cand
                    && p != c
                {
                    // this probably isn't a valid choice (TODO: needs more thought)
                    continue 'next_c;
                }
            }

            let mut next_patch = n.clone();
            next_patch.push((np, next_c));

            // println!("resulting grid after guess");
            // pretty_print_grid(&next_grid);
            // println!();
            // println!();
            q.push_front(next_patch);
        }
    }

    result.into_iter().collect_vec()
}

fn find_damaged_areas(grid: &CharGrid) -> Vec<Vec<CharGridIndexRC>> {
    let mut unspec_points: HashSet<_> = grid
        .enumerate_chars_rc()
        .filter_map(|(p, c)| if c == '.' { Some(p) } else { None })
        .collect();

    let mut result = vec![];

    while !unspec_points.is_empty() {
        let next_start = unspec_points.iter().next().unwrap().clone();
        unspec_points.remove(&next_start);
        let mut this_area = vec![];

        let mut q = VecDeque::new();
        q.push_back(next_start);

        while let Some(n) = q.pop_front() {
            if this_area.contains(&n) {
                continue;
            }

            unspec_points.remove(&n);

            this_area.push(n);

            for (np, nc) in grid.enumerate_4_neighbors(n) {
                if nc != '.' {
                    continue;
                }

                q.push_back(np);
            }
        }
        result.push(this_area);
    }

    result
}

fn resolve_all(grid: &mut CharGrid) -> bool {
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

        let resolved = match resolve(possible_connections) {
            Ok(r) => r,
            Err(err) => {
                // found a contradiction
                return false;
            }
        };

        if let Some(r) = resolved {
            // grid[n] = r; // TODO: implement IndexMut?
            // println!(" => setting {n} to {r}");
            grid.set_index_rc(n, r);

            for x in [nleft, nright, nup, ndown].into_iter() {
                dirty.push_back(x);
            }
        }
    }

    return true;
}

// Some(true) -> valid and complete, success
// Some(false) -> invalid, backtrack
// None -> unsure
fn check_validity(g: &CharGrid, log: bool) -> Option<bool> {
    let unspecified_points = g.enumerate_chars_rc().filter(|&(_, c)| c == '.').count();

    let mut points_to_check: HashSet<_> = g
        .enumerate_chars_rc()
        .filter_map(|(p, c)| if c != '.' && c != '#' { Some(p) } else { None })
        .collect();

    let mut loops_found = 0;
    let mut paths_checked = 0;
    let mut has_invalid_loop = false;
    'to_check: while !points_to_check.is_empty() {
        let mut this_loop_contains_00 = false;
        let next_start = points_to_check.iter().next().unwrap().clone();
        points_to_check.remove(&next_start);
        let c = g[next_start];

        let mut dir = pick_a_direction(c);
        let mut pos = next_start;

        paths_checked += 1;

        loop {
            if pos == CharGridIndexRC::zero() {
                this_loop_contains_00 = true;
            }

            pos = pos + dir;

            points_to_check.remove(&pos);

            if pos == next_start {
                loops_found += 1;
                if !this_loop_contains_00 {
                    has_invalid_loop = true;
                    break 'to_check;
                }
                // otherwise found a loop
                continue 'to_check;
            }

            let c = g[pos];

            let next_dir = follow_path(c, dir);
            match next_dir {
                Some(d) => dir = d,
                None => {
                    // ran out of path without finding a loop
                    continue 'to_check;
                }
            }
        }
    }

    if log {
        println!(
            "validity check: paths={paths_checked} loops={loops_found} unspec={unspecified_points} has_invalid_loop={has_invalid_loop}"
        );
    }

    if has_invalid_loop {
        Some(false)
    } else if paths_checked == 1 && loops_found == 1 && unspecified_points == 0 {
        Some(true)
    } else if loops_found > 1 {
        Some(false)
    } else {
        None
    }
}

fn pick_a_direction(c: char) -> RCDirection {
    if connects_when_on_left(c) == Some(true) {
        return RCDirection::right();
    } else if connects_when_on_right(c) == Some(true) {
        return RCDirection::left();
    } else if connects_when_above(c) == Some(true) {
        return RCDirection::down();
    } else if connects_when_below(c) == Some(true) {
        return RCDirection::up();
    } else {
        panic!()
    }
}

fn follow_path(c: char, mut dir: RCDirection) -> Option<RCDirection> {
    match c {
        '.' => {
            /*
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

            */
            None
        }
        '|' => {
            assert!(dir == RCDirection::down() || dir == RCDirection::up());
            return Some(dir);
        }
        '-' => {
            assert!(dir == RCDirection::left() || dir == RCDirection::right());
            return Some(dir);
        }
        'L' => {
            if dir == RCDirection::down() {
                dir = RCDirection::right();
            } else if dir == RCDirection::left() {
                dir = RCDirection::up();
            } else {
                panic!("L with {dir}");
            }
            return Some(dir);
        }
        'F' => {
            if dir == RCDirection::up() {
                dir = RCDirection::right();
            } else if dir == RCDirection::left() {
                dir = RCDirection::down();
            } else {
                panic!("F with {dir}");
            }
            return Some(dir);
        }
        'J' => {
            if dir == RCDirection::down() {
                dir = RCDirection::left();
            } else if dir == RCDirection::right() {
                dir = RCDirection::up();
            } else {
                panic!("J with {dir}");
            }
            return Some(dir);
        }
        '7' => {
            if dir == RCDirection::right() {
                dir = RCDirection::down();
            } else if dir == RCDirection::up() {
                dir = RCDirection::left();
            } else {
                panic!("7 with {dir}");
            }
            return Some(dir);
        }
        _ => panic!(),
    }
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
            return Err("three known but inconsistent".to_string());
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
            return Err("four known but inconsistent".to_string());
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
