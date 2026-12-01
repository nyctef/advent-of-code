use std::collections::HashMap;
use std::env;
use std::fs;

use itertools::Itertools;


fn main() {

    let file = fs::read_to_string("./inputs/day01.txt").unwrap();

    let lines = file.lines().map(|l| l.parse::<i64>().unwrap()).collect_vec();
    println!("lines count={}", lines.len());
    let mut counts: HashMap<i64, i64> = HashMap::new();
    for l in lines {
        *counts.entry(l).or_insert(0) += 1;
    }
    dbg!(&counts);
    let top = counts.iter().sorted_by_key(|(_, v)| -**v).take(3).map(|(k, _)| k);
    let result: i64 = top.product();
    println!("result={}", result);
}
