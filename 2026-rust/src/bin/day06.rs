use aoc_2026::util::*;
use color_eyre::eyre::Result;
use derive_more::{Add, Constructor, Sub};
use itertools::Itertools;
use std::collections::{HashMap, HashSet, VecDeque};

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 6)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, String) {
    let mut connections = HashMap::<u64, HashSet<u64>>::new();
    for line in input.trim().lines() {
        let (s, t) = line.split_once('-').unwrap();
        let v1 = s.parse().unwrap();
        let v2 = t.split(',').map(|x| x.parse().unwrap()).collect_vec();
        connections.entry(v1).or_default().extend(&v2);
        for other in v2 {
            connections.entry(other).or_default().insert(v1);
        }
    }

    // corners are any light with only two connections
    let corners = connections
        .iter()
        .filter(|(_, v)| v.len() == 2)
        .map(|(k, _)| k)
        .copied()
        .collect_vec();
    assert_eq!(corners.len(), 4);

    // the center point is the one point that's the same distance from all corners.
    // given we know the grid is exactly square, we can figure out the distance
    // to the center point in advance
    let sqrt = (connections.len() as f64).sqrt() as u64;
    println!("{} sqrt {}", connections.len(), sqrt);
    let target_distance = sqrt - 1;

    let mut trianguations = Vec::<HashSet<u64>>::new();
    for &corner in &corners {
        let mut q = VecDeque::new();
        let mut seen = HashSet::new();
        let mut found = HashSet::new();
        q.push_back((target_distance, corner));
        while let Some((dist, n)) = q.pop_front() {
            if !seen.insert(n) {
                continue;
            }
            if dist == 0 {
                found.insert(n);
                continue;
            }
            for &next in connections[&n].iter() {
                q.push_back((dist - 1, next));
            }
        }
        trianguations.push(found);
    }

    let intersection = trianguations
        .into_iter()
        .reduce(|acc, e| acc.intersection(&e).copied().collect())
        .unwrap();

    assert_eq!(
        intersection.len(),
        1,
        "there should be exactly one center point"
    );

    let part1 = *intersection.iter().next().unwrap();

    let mut part2 = "???".to_owned();

    // edges are any lights with three connections
    let edges: HashSet<u64> = connections
        .iter()
        .filter(|(_, v)| v.len() == 3)
        .map(|(k, _)| k)
        .copied()
        .collect();

    // calculate the direction vectors (offsets) between lights, since these
    // will be the same regardless of translation
    let l1 = XY::new(47, 30);
    let l2 = XY::new(29, 59);
    let l3 = XY::new(56, 35);
    let l1l2 = l2 - l1;
    let l2l3 = l3 - l2;
    let l3l1 = l1 - l3;

    // test various orientations:
    // first, pick a top-left corner
    'each_corner: for &corner in &corners {
        // then pick which edges are the x and y axis
        for low_is_x in [true, false] {
            let (e1, e2) = connections[&corner]
                .iter()
                .copied()
                .collect_tuple()
                .unwrap();
            let switch = low_is_x != (e1 < e2);
            let (x1, y1) = if switch { (e2, e1) } else { (e1, e2) };
            let x_edge = find_points_along_edge(&connections, &edges, &corners, corner, x1);
            let y_edge = find_points_along_edge(&connections, &edges, &corners, corner, y1);

            // for each coordinate, find its position on the grid based on distance to either of those
            // edges
            let mut grid_coordinates: HashMap<u64, XY> = HashMap::new();
            for p in [1, 2, 3, 2026] {
                grid_coordinates.insert(p, find_dists_to_edge(&connections, &x_edge, &y_edge, p));
            }

            let vl1 = grid_coordinates[&1];
            let vl2 = grid_coordinates[&2];
            let vl3 = grid_coordinates[&3];

            // check the direction vector between our "virtual" grid points
            let vl1l2 = vl2 - vl1;
            let vl2l3 = vl3 - vl2;
            let vl3l1 = vl1 - vl3;

            // ... if this is the correct orientation, then the offsets between lights
            // will match those for the real coordinates
            if vl1l2 == l1l2 && vl2l3 == l2l3 && vl3l1 == l3l1 {
                // and apply the difference to find the real coordinate for 2026
                let after_offset = grid_coordinates[&2026] + l1 - vl1;
                part2 = format!("{},{}", after_offset.0, after_offset.1);
                break 'each_corner;
            }
        }
    }

    (part1, part2)
}

fn find_dists_to_edge(
    connections: &HashMap<u64, HashSet<u64>>,
    x_edge: &HashSet<u64>,
    y_edge: &HashSet<u64>,
    start: u64,
) -> XY {
    let mut d1 = Dijkstra::new(|&(_, k)| k);
    d1.push((0, start));
    let (dx, _) = d1
        .run_single(
            |(d, p)| connections[&p].iter().map(|&n| (d + 1, n)).collect_vec(),
            |(_, p)| x_edge.contains(p),
        )
        .unwrap();

    let mut d2 = Dijkstra::new(|&(_, k)| k);
    d2.push((0, start));
    let (dy, _) = d2
        .run_single(
            |(d, p)| connections[&p].iter().map(|&n| (d + 1, n)).collect_vec(),
            |(_, p)| y_edge.contains(p),
        )
        .unwrap();

    XY::new(dx as i64, dy as i64)
}

fn find_points_along_edge(
    connections: &HashMap<u64, HashSet<u64>>,
    edges: &HashSet<u64>,
    corners: &[u64],
    first_corner: u64,
    start: u64,
) -> HashSet<u64> {
    let mut q = VecDeque::new();
    let mut seen = HashSet::new();
    q.push_back(start);
    while let Some(n) = q.pop_front() {
        if !seen.insert(n) {
            continue;
        }
        for &next in connections[&n].iter() {
            if next == first_corner {
                continue;
            }
            if edges.contains(&next) {
                q.push_back(next);
            }

            if corners.contains(&next) {
                seen.insert(next);
                return seen;
            }
        }
    }

    panic!("other corner not found");
}

#[derive(Debug, Eq, PartialEq, Constructor, Add, Sub, Clone, Copy)]
struct XY(i64, i64);

#[test]
fn test_example1() {
    let input = r###"
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"###;
    let (part1, _) = solve_for(input);

    assert_eq!(part1, 6);
}
