use std::{fs, time::Instant};

const PATTERN: &str = "roygbv";

fn solve(input: &str) -> (u64, u64) {
    let mut waypoint_generator = PATTERN.chars().cycle().peekable();
    let binding = fs::read_to_string(input).unwrap();
    let program = binding.chars();
    let p1 = program.clone().fold(0, |a, c| {
        let mut dist = 0;
        loop {
            waypoint_generator.next();
            dist += 1;
            if waypoint_generator.peek().unwrap() == &c {
                break;
            }
        }
        a + dist
    });

    waypoint_generator = PATTERN.chars().cycle().peekable();
    let mut sorted_program = program.clone().collect::<Vec<_>>();

    sorted_program.sort_by_key(|c| {
        let pos = PATTERN.chars().position(|x| x == *c).unwrap();
        (6 - pos) % 6
    });
    let p2 = sorted_program.iter().fold(0, |a, c| {
        let mut dist = 0;
        loop {
            waypoint_generator.next();
            dist += 1;
            if waypoint_generator.peek().unwrap() == c {
                break;
            }
        }
        a + dist
    });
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
