use std::collections::{
    HashMap, VecDeque,
    hash_map::Entry::{Occupied, Vacant},
};

use aoc_2026::util::*;
use color_eyre::{SectionExt, eyre::Result};
use derive_more::Constructor;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 12)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, u64) {
    let mut part1 = 0;
    let mut part2 = 0;

    let rooms: HashMap<char, Room> = input
        .trim()
        .split("\n\n\n")
        .map(|ls| {
            let (room, recursive, mundane) = ls.split("\n\n").collect_tuple().unwrap();
            let room = room.chars().nth(6).unwrap();
            let recursive = CharGrid::from_string(recursive);
            let mundane = CharGrid::from_string(mundane);

            (room, Room::new(room, recursive, mundane))
        })
        .collect();
    let size = rooms.values().next().unwrap().mundane.width();
    let room_names = rooms.keys();

    let mut recursive_dists = HashMap::new();

    for room in rooms.values() {
        recursive_dists.insert((0, room.name), find_dists_mundane(&room.mundane));
    }

    // dbg!(&rooms, &recursive_dists);

    for room_name in room_names {
        println!("room: {room_name}");
        for r in 0..size {
            let dists_from_left = find_dists_recursive_inner(
                1,
                &rooms,
                &recursive_dists,
                *room_name,
                CharGridIndexRC::new(r, 0),
                true,
            );

            // println!("{dists_from_left:?}");

            if let Some(d) = dists_from_left.get(&(CharGridIndexRC::new(size / 2, size), true)) {
                println!("found dist {d} from {r} to right mid");
            }
        }
    }

    (part1, part2)
}

#[derive(Debug, Constructor)]
struct Room {
    name: char,
    recursive: CharGrid,
    mundane: CharGrid,
}

#[derive(Debug, Constructor, Clone, Copy)]
struct Paths {
    left_right: Option<usize>,
    top_bot: Option<usize>,
    left_top: Option<usize>,
    left_bot: Option<usize>,
    right_top: Option<usize>,
    right_bot: Option<usize>,
}

fn find_dists_mundane(g: &CharGrid) -> Paths {
    assert!(g.width() == g.height());
    assert!(g.width() % 2 == 1);
    let offset = g.width() / 2;

    let left = CharGridIndexRC::new(offset, 0);
    let right = CharGridIndexRC::new(offset, g.width() - 1);
    let top = CharGridIndexRC::new(0, offset);
    let bot = CharGridIndexRC::new(g.height() - 1, offset);

    let dists_from_left = find_dists_mundane_inner(g, left);
    let left_right = dists_from_left.get(&right).copied();
    let left_top = dists_from_left.get(&top).copied();
    let left_bot = dists_from_left.get(&bot).copied();

    let dists_from_right = find_dists_mundane_inner(g, right);
    let right_top = dists_from_right.get(&top).copied();
    let right_bot = dists_from_right.get(&bot).copied();

    let dists_from_top = find_dists_mundane_inner(g, top);
    let top_bot = dists_from_top.get(&bot).copied();

    Paths::new(
        left_right, top_bot, left_top, left_bot, right_top, right_bot,
    )
}

fn find_dists_mundane_inner(
    g: &CharGrid,
    start: CharGridIndexRC,
) -> HashMap<CharGridIndexRC, usize> {
    let mut dists = HashMap::new();
    let mut q = VecDeque::new();
    q.push_back((start, 0));
    while let Some((pos, cost)) = q.pop_front() {
        let entry = dists.entry(pos);
        match entry {
            Occupied(_) => {
                continue;
            }
            Vacant(v) => {
                v.insert_entry(cost);
                for (next_pos, next_c) in g.enumerate_4_neighbors(pos) {
                    if next_c == '#' {
                        continue;
                    }
                    q.push_back((next_pos, cost + 1));
                }
            }
        }
    }

    dists
}

fn find_dists_recursive_inner(
    this_level: usize,
    rooms: &HashMap<char, Room>,
    recur_dists: &HashMap<(usize, char), Paths>,
    room_name: char,
    start: CharGridIndexRC,
    start_left: bool,
) -> HashMap<(CharGridIndexRC, bool), usize> {
    let grid = &rooms[&room_name].recursive;

    // produces a dists grid which is one larger in width/height
    // compared to the grid size - since we have to account for
    // the fact that we move between the edges of rooms (fenceposts)

    let mut result_dists = HashMap::new();
    let mut q = VecDeque::new();
    q.push_back((start, start_left, 0));
    while let Some((pos, is_left, cost)) = q.pop_front() {
        // we're on the top-left edge of the cell at `pos`. `left` is
        // true if we're on the left edge, false if we're on the top
        // edge

        if !grid.is_in_bounds(pos) {
            if pos.row == grid.height() || pos.col == grid.width() {
                // right or bottom edge

                // TODO: we also need to handle the case where we're
                // measuring from bot -> right, so we start in this condition
                // maybe inject a goal func? probably necessary if we're
                // rewriting this for dijkstra anyway

                result_dists.insert((pos, is_left), cost);
            }
            continue;
        }

        let entry = result_dists.entry((pos, is_left));

        let top = false;
        let left = true;

        match entry {
            Occupied(o) => {
                if *o.get() < cost {
                    // todo!("need to dijkstra") TODO
                }
                continue;
            }
            Vacant(v) => {
                v.insert_entry(cost);
                let mut candidates = vec![];
                if is_left {
                    let current_room_name = grid[pos];
                    let cr = recur_dists[&(this_level - 1, current_room_name)];
                    let left_room_name = grid.index_opt(pos + RCDirection::left());
                    candidates.extend_from_slice(&[
                        (pos, top, cr.left_top), // up-right to the top edge of this room
                        (pos + RCDirection::right(), left, cr.left_right), // across to the left edge of next room
                        (pos + RCDirection::down(), top, cr.left_bot), // right-down to the top edge of below room
                    ]);

                    if let Some(left_room_name) = left_room_name {
                        let lr = recur_dists[&(this_level - 1, left_room_name)];
                        candidates.extend_from_slice(&[
                            (pos + RCDirection::left(), top, lr.right_top), // up-left to top edge of last room
                            (pos + RCDirection::left(), left, lr.left_right), // across to left edge of last room
                            (
                                pos + RCDirection::left() + RCDirection::down(),
                                top,
                                lr.right_bot,
                            ), // across to top edge of room left and down
                        ]);
                    }
                } else {
                    let current_room_name = grid[pos];
                    let cr = recur_dists[&(this_level - 1, current_room_name)];
                    let up_room_name = grid.index_opt(pos + RCDirection::up());
                    candidates.extend_from_slice(&[
                        (pos, left, cr.left_top), // down-left to left edge of this room
                        (pos + RCDirection::down(), top, cr.top_bot), // straight down through this room
                        (pos + RCDirection::right(), left, cr.right_top), // down-right through this room, hit left edge of next room
                    ]);

                    if let Some(up_room_name) = up_room_name {
                        let ur = recur_dists[&(this_level - 1, up_room_name)];
                        candidates.extend_from_slice(&[
                            (pos + RCDirection::up(), left, ur.left_bot), // up-left to left edge of above room
                            (pos + RCDirection::up(), top, ur.top_bot), // straight up through above room
                            (
                                pos + RCDirection::up() + RCDirection::right(),
                                left,
                                ur.right_bot,
                            ), // up then right to left edge of that room
                        ]);
                    }
                };

                for (next_pos, next_edge, additional_cost) in candidates {
                    if let Some(additional_cost) = additional_cost {
                        q.push_back((next_pos, next_edge, cost + additional_cost));
                    }
                }
            }
        }
    }

    result_dists
}

#[test]
fn test_example1() {
    let input = r###"
Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room "t":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room "9":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room "2":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##
"###;
    let (part1, _) = solve_for(input);

    assert_eq!(part1, 19472200);
}
