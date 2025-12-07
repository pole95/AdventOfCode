use std::{
    collections::{HashSet, VecDeque},
    fs,
    time::Instant,
};

fn solve(input: &str) -> (u64, u64) {
    let inp = fs::read_to_string(input).unwrap();
    let mut start_point = (0, 0);
    let mut splitters = HashSet::new();
    let mut paths_per_x = vec![0; 200];
    inp.lines().enumerate().for_each(|(y, line)| {
        line.chars().enumerate().for_each(|(x, c)| match c {
            'S' => {
                start_point = (x, y);
                paths_per_x[x] = 1;
            }
            '^' => {
                splitters.insert((x, y));
                paths_per_x[x - 1] += paths_per_x[x];
                paths_per_x[x + 1] += paths_per_x[x];
                paths_per_x[x] = 0;
            }
            _ => {}
        })
    });

    let mut q = VecDeque::from([start_point]);
    let max_y = *splitters.iter().map(|(_, y)| y).max().unwrap();
    let mut visited_splitters = HashSet::new();
    while let Some(pt) = q.pop_front() {
        let next_pt = (pt.0, pt.1 + 1);
        if next_pt.1 > max_y {
            break;
        }
        if splitters.contains(&next_pt) {
            if !visited_splitters.contains(&next_pt) {
                q.push_back((next_pt.0 - 1, next_pt.1));
                q.push_back((next_pt.0 + 1, next_pt.1));
                visited_splitters.insert(next_pt);
            }
        } else {
            q.push_back(next_pt);
        }
    }

    (visited_splitters.len() as u64, paths_per_x.iter().sum())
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
