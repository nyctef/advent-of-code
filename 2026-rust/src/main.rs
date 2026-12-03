use std::collections::HashMap;
use std::fs;

use itertools::Itertools;

fn main() {
    day01();
    day02();
}

fn day01() {
    let file = fs::read_to_string("./inputs/day01.txt").unwrap();

    let lines = file
        .lines()
        .map(|l| l.parse::<i64>().unwrap())
        .collect_vec();
    println!("lines count={}", lines.len());
    let mut counts: HashMap<i64, i64> = HashMap::new();
    for l in lines {
        *counts.entry(l).or_insert(0) += 1;
    }
    dbg!(&counts);
    let top = counts
        .iter()
        .sorted_by_key(|(_, v)| -**v)
        .take(3)
        .map(|(k, _)| k);
    let result: i64 = top.product();
    println!("result={}", result);
}

fn day02() {
    let file_str = fs::read_to_string("./inputs/day02.txt").unwrap();
    // let file_str = "vrvbvg";
    let input = file_str.as_bytes();
    let colors = "rvbgyo".as_bytes();

    let mut total_count = 0;
    let mut pos: usize = 0;
    for &i in input {
        let mut count = 0;
        let mut next_pos = pos;
        loop {
            next_pos = (next_pos + 1) % colors.len();
            count += 1;
            if colors[next_pos] == i {
                break;
            }
        }
        total_count += count;
        pos = next_pos;
    }
    println!("d2p1 {}", total_count);

    let mut furthest_count = 0;
    for &c in colors {
        let count = input.iter().filter(|&&i| i == c).count();
        if count > 0 {
            furthest_count += 5;
            furthest_count += 6 * (count - 1);
        }
    }

    println!("d2p2 {}", furthest_count);
}
