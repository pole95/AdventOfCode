use std::{collections::HashSet, fs, time::Instant};

fn solve(input: &str) -> (u64, u64) {
    let binding = fs::read_to_string(input).unwrap();

    let trees: HashSet<(i64, i64)> = binding
        .lines()
        .enumerate()
        .flat_map(|(y, line)| {
            line.chars()
                .enumerate()
                .filter_map(move |(x, c)| (c == '#').then_some((x as i64, y as i64)))
        })
        .collect();
    let mut res1 = 0;
    let mut res2 = 0;

    for &(x, y) in &trees {
        for &(x2, y2) in &trees {
            let mut count_p1 = true;
            let mut count_p2 = true;
            if y2 != y || x2 <= x {
                count_p1 = false;
            }
            if y2 < y || x2 <= x {
                count_p2 = false;
            }
            if !(count_p1 || count_p2) {
                continue;
            }
            let (dx, dy) = (x2 - x, y2 - y);
            if trees.contains(&(x, y + dx)) && trees.contains(&(x2, y + dx)) && count_p1 {
                res1 += 1;
            }
            if trees.contains(&(x + dy, y - dx)) && trees.contains(&(x2 + dy, y2 - dx)) && count_p2
            {
                res2 += 1;
            }
        }
    }

    (res1, res2)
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
