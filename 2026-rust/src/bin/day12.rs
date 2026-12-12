use std::collections::{
    HashMap, VecDeque,
    hash_map::Entry::{Occupied, Vacant},
};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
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
    let room_names = rooms.keys().collect_vec();

    let mut recursive_dists = HashMap::new();

    for room in rooms.values() {
        recursive_dists.insert((0, room.name), find_dists_mundane(&room.mundane));
    }

    // dbg!(&rooms, &recursive_dists);

    for tier in 1..=9 {
        println!("tier {tier}");
        for &room_name in &room_names {
            println!("room: {room_name}");

            let offset = size / 2;
            let left = (CharGridIndexRC::new(offset, 0), Side::Left);
            let right = (CharGridIndexRC::new(offset, size), Side::Left);
            let top = (CharGridIndexRC::new(0, offset), Side::Top);
            let bot = (CharGridIndexRC::new(size, offset), Side::Top);

            let dists_from_left = find_dists_recursive_inner(
                tier,
                &rooms,
                &recursive_dists,
                *room_name,
                left.0,
                left.1,
                &vec![right, top, bot],
            );
            let left_right = dists_from_left.get(&right).copied();
            let left_top = dists_from_left.get(&top).copied();
            let left_bot = dists_from_left.get(&bot).copied();

            // dbg!(left_right, left_top, left_bot);

            let dists_from_right = find_dists_recursive_inner(
                tier,
                &rooms,
                &recursive_dists,
                *room_name,
                right.0,
                right.1,
                &vec![top, bot],
            );
            let right_top = dists_from_right.get(&top).copied();
            let right_bot = dists_from_right.get(&bot).copied();

            let dists_from_top = find_dists_recursive_inner(
                tier,
                &rooms,
                &recursive_dists,
                *room_name,
                top.0,
                top.1,
                &vec![bot],
            );
            let top_bot = dists_from_top.get(&bot).copied();

            let paths = Paths::new(
                left_right, top_bot, left_top, left_bot, right_top, right_bot,
            );

            recursive_dists.insert((tier, *room_name), paths);
        }

        println!(
            "T width at tier {tier}: {}",
            recursive_dists[&(tier, 'T')].left_right.unwrap()
        );
        // dbg!(&recursive_dists.keys().sorted().collect_vec());
    }

    let x = recursive_dists[&(9, 'T')];
    let part1 = x.left_right.expect("aargh") - 1;

    (part1 as u64, part2)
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
        left_right.map(|x| x + 1),
        top_bot.map(|x| x + 1),
        left_top.map(|x| x + 1),
        left_bot.map(|x| x + 1),
        right_top.map(|x| x + 1),
        right_bot.map(|x| x + 1),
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

#[derive(Debug, Constructor, Eq, PartialEq, Clone)]
struct State1 {
    cost: usize,
    pos: CharGridIndexRC,
    is_left: Side,
}

impl PartialOrd for State1 {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        self.cost.partial_cmp(&other.cost)
    }
}
impl Ord for State1 {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.partial_cmp(other).unwrap()
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
enum Side {
    Left,
    Top,
}

fn find_dists_recursive_inner(
    this_level: usize,
    rooms: &HashMap<char, Room>,
    recur_dists: &HashMap<(usize, char), Paths>,
    room_name: char,
    start: CharGridIndexRC,
    start_side: Side,
    target_points: &[(CharGridIndexRC, Side)],
) -> HashMap<(CharGridIndexRC, Side), usize> {
    let grid = &rooms[&room_name].recursive;

    // produces a dists grid which is one larger in width/height
    // compared to the grid size - since we have to account for
    // the fact that we move between the edges of rooms (fenceposts)

    assert!(grid.height() == grid.width());
    let size = grid.height();

    let mut dij = Dijkstra::new(|s: &State1| (s.pos, s.is_left));
    dij.push(State1::new(0, start, start_side));

    let results = dij.run_all(
        |s| {
            let cost = s.cost;
            let pos = s.pos;
            let is_left = s.is_left;
            let mut candidates = vec![];
            if is_left == Side::Left {
                let current_room_name = grid.index_opt(pos);
                let left_room_name = grid.index_opt(pos + RCDirection::left());
                if let Some(current_room_name) = current_room_name {
                    // recur_dists
                    //     .get(&(this_level - 1, current_room_name))
                    //     .expect(&format!("key: {} {current_room_name}", this_level - 1));
                    let cr = recur_dists[&(this_level - 1, current_room_name)];
                    candidates.extend_from_slice(&[
                        (pos, Side::Top, cr.left_top), // up-right to the top edge of this room
                        (pos + RCDirection::right(), Side::Left, cr.left_right), // across to the left edge of next room
                        (pos + RCDirection::down(), Side::Top, cr.left_bot), // right-down to the top edge of below room
                    ]);
                }

                if let Some(left_room_name) = left_room_name {
                    let lr = recur_dists[&(this_level - 1, left_room_name)];
                    candidates.extend_from_slice(&[
                        (pos + RCDirection::left(), Side::Top, lr.right_top), // up-left to top edge of last room
                        (pos + RCDirection::left(), Side::Left, lr.left_right), // across to left edge of last room
                        (
                            pos + RCDirection::left() + RCDirection::down(),
                            Side::Top,
                            lr.right_bot,
                        ), // across to top edge of room left and down
                    ]);
                }
            } else {
                let current_room_name = grid.index_opt(pos);
                let up_room_name = grid.index_opt(pos + RCDirection::up());
                if let Some(current_room_name) = current_room_name {
                    let cr = recur_dists[&(this_level - 1, current_room_name)];
                    candidates.extend_from_slice(&[
                        (pos, Side::Left, cr.left_top), // down-left to left edge of this room
                        (pos + RCDirection::down(), Side::Top, cr.top_bot), // straight down through this room
                        (pos + RCDirection::right(), Side::Left, cr.right_top), // down-right through this room, hit left edge of next room
                    ]);
                }

                if let Some(up_room_name) = up_room_name {
                    let ur = recur_dists[&(this_level - 1, up_room_name)];
                    candidates.extend_from_slice(&[
                        (pos + RCDirection::up(), Side::Left, ur.left_bot), // up-left to left edge of above room
                        (pos + RCDirection::up(), Side::Top, ur.top_bot), // straight up through above room
                        (
                            pos + RCDirection::up() + RCDirection::right(),
                            Side::Left,
                            ur.right_bot,
                        ), // up then right to left edge of that room
                    ]);
                }
            };

            // dbg!(&candidates);

            let mut valid_candidates = vec![];

            for (next_pos, next_edge, additional_cost) in candidates {
                if next_pos.row > size || next_pos.col > size {
                    // nonstandard check since we expect to go 1 extra off the right or bottom
                    continue;
                }

                if let Some(additional_cost) = additional_cost {
                    valid_candidates.push(State1::new(cost + additional_cost, next_pos, next_edge));
                }
            }

            valid_candidates
        },
        |s| target_points.contains(&(s.pos, s.is_left)),
    );

    // dbg!(&results);

    results
        .into_iter()
        .map(|r| ((r.pos, r.is_left), r.cost))
        .collect()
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
