use std::collections::{HashMap, HashSet, VecDeque};

use aoc_2026::util::*;
use color_eyre::eyre::Result;
use itertools::Itertools;

pub fn main() -> Result<()> {
    color_eyre::install()?;

    let input = get_input(2026, 6)?;

    let (part1, part2) = solve_for(&input);

    println!("Part 1: {} | Part 2: {}", part1, part2);
    Ok(())
}

fn solve_for(input: &str) -> (u64, u64) {
    let mut part1 = 0;
    let mut part2 = 0;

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

    let corners = connections
        .iter()
        .filter(|(_, v)| v.len() == 2)
        .map(|(k, _)| k)
        .collect_vec();
    assert_eq!(corners.len(), 4);

    let sqrt = (connections.len() as f64).sqrt() as u64;
    println!("{} sqrt {}", connections.len(), sqrt);
    let target_distance = sqrt - 1;

    let mut trianguations = Vec::<HashSet<u64>>::new();
    for corner in corners {
        let mut q = VecDeque::new();
        let mut seen = HashSet::new();
        let mut found = HashSet::new();
        q.push_back((target_distance, corner));
        while let Some((dist, n)) = q.pop_front() {
            if !seen.insert(n) {
                continue;
            }
            if dist == 0 {
                found.insert(*n);
                continue;
            }
            for next in connections[n].iter() {
                q.push_back((dist - 1, next));
            }
        }
        trianguations.push(found);
    }

    let intersection = trianguations
        .into_iter()
        .reduce(|acc, e| acc.intersection(&e).copied().collect())
        .unwrap();

    assert_eq!(intersection.len(), 1);

    part1 = *intersection.iter().next().unwrap();

    (part1, part2)
}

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
    let (part1, part2) = solve_for(input);

    assert_eq!(part1, 6);
    assert_eq!(part2, 0);
}
