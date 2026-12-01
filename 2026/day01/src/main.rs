use itertools::Itertools;
use std::{collections::HashMap, fs, time::Instant};

fn solve(input: &str) -> (u64, u64) {
    let id_freq = fs::read_to_string(input)
        .unwrap()
        .lines()
        .map(|s| s.parse::<u64>().unwrap())
        .fold(HashMap::<u64, usize>::new(), |mut m, k| {
            *m.entry(k).or_default() += 1;
            m
        })
        .into_iter()
        .sorted_by_key(|v| v.1)
        .rev()
        .collect::<Vec<_>>();
    let p1 = id_freq
        .clone()
        .drain(..3)
        .into_iter()
        .fold(1, |a, (k, _)| a * k);
    let p2 = id_freq
        .clone()
        .iter()
        .rev()
        .collect::<Vec<_>>()
        .drain(..3)
        .into_iter()
        .fold(1, |a, (k, _)| a * k);

    (p1, p2)
}

fn main() {
    let s = Instant::now();
    let sol = solve("input.txt");
    let e = Instant::now();
    let dur = e - s;

    println!("Part 1: {}", sol.0);
    println!("Part 2: {}", sol.1);
    println!("Duration: {} µs", dur.as_micros())
}
