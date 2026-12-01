use std::collections::HashMap;

use itertools::Itertools;

const INPUT: &str = include_str!("../../input/day_1.txt");

fn parse() -> Vec<usize> {
    INPUT
        .trim()
        .lines()
        .map(|line| line.parse().unwrap())
        .collect()
}

fn part1() -> usize {
    let mut counts = HashMap::new();
    for n in parse() {
        *counts.entry(n).or_insert(0) += 1;
    }
    counts
        .iter()
        .sorted_by_key(|t| -t.1)
        .map(|t| t.0)
        .take(3)
        .product()
}

fn part2() -> usize {
    let mut counts = HashMap::new();
    for n in parse() {
        *counts.entry(n).or_insert(0) += 1;
    }
    counts
        .iter()
        .sorted_by_key(|t| t.1)
        .map(|t| t.0)
        .take(3)
        .product()
}

fn main() {
    println!("Part 1: {}", part1());
    println!("Part 2: {}", part2());
}
