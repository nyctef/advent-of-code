use aoc_2026::util::*;
use color_eyre::eyre::Result;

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
        if c != '#' {
            continue;
        }
        let mut dist = 1;
        loop {
            let right = start_pos + RCDirection::new(0, dist);
            let bottom = start_pos + RCDirection::new(dist, 0);
            let bottom_right = start_pos + RCDirection::new(dist, dist);

            let (a, b, c) = (
                grid.index_opt(right),
                grid.index_opt(bottom),
                grid.index_opt(bottom_right),
            );
            if let (Some(x), Some(y), Some(z)) = (a, b, c)
                && x == '#'
                && y == '#'
                && z == '#'
            {
                part1 += 1;
            }

            dist += 1;
            if dist > range {
                break;
            }
        }
    }

    let mut part2: u64 = 0;
    for (start_pos, c) in grid.enumerate_chars_rc() {
        if c != '#' {
            continue;
        }
        for te in top_edges(start_pos, grid.width(), grid.height()) {
            let (rdiff, cdiff) = (te.rowdiff, te.coldiff);
            // println!("start_pos={start_pos} c={c} te={te}");
            let right = start_pos + RCDirection::new(rdiff, cdiff);
            let bot = right + RCDirection::new(cdiff, -rdiff);
            let left = bot + RCDirection::new(-rdiff, -cdiff);

            let (a, b, c) = (
                grid.index_opt(right),
                grid.index_opt(bot),
                grid.index_opt(left),
            );
            if let (Some(x), Some(y), Some(z)) = (a, b, c)
                && x == '#'
                && y == '#'
                && z == '#'
            {
                // println!("found square");
                part2 += 1;
            }
        }
    }
    Ok((part1, part2))
}

fn top_edges(
    start: CharGridIndexRC,
    width: usize,
    height: usize,
) -> impl Iterator<Item = RCDirection> + use<> {
    /*

    given a starting point A on a grid like:

    <-  w ->
    ........  ^
    ....ABBB  |
    .....BBB  |
    .....BBB  h
    .....BBB  |
    .....BBB  v

    we want to generate all directions A->B which could be the top-rightmost edge of a square

    */

    let mut result = vec![];
    let _range = width - start.col;

    for row_diff in 0..(height - start.row) {
        for col_diff in 1..(width - start.col) {
            let r = row_diff;
            // dbg!(width, col_diff);
            let c = col_diff;

            result.push(RCDirection::new(r as isize, c as isize));
        }
    }

    result.into_iter()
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
    assert_eq!(part2, 1);
    Ok(())
}

#[test]
fn test_example2() -> Result<()> {
    let input = r###"
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
"###;
    let (part1, part2) = solve_for(input)?;

    assert_eq!(part1, 0);
    assert_eq!(part2, 6);
    Ok(())
}
