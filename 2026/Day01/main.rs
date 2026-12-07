
use std::fs::read_to_string;
use std::collections::HashMap;

fn main() {
    println!("Part 1 Test result: {}", part1("sampleInput.txt"));
    println!("Part 1 result: {}", part1("input.txt"));
    println!("Part 2 Test result: {}", part2("sampleInput.txt"));
    println!("Part 2 result: {}", part2("input.txt"));
}

fn part1(path: &str) -> u32 {
    
    let mut id_map = HashMap::new();
    for line in read_to_string(path).unwrap().lines().map(|x| x.parse::<u32>().unwrap()) {
        let id_count = id_map.entry(line).or_insert(0);
        *id_count += 1;
    }
    let mut vector = id_map.into_iter().collect::<Vec<_>>();
    vector.sort_by(|x,y| y.1.cmp(&x.1));
    let result = vector[0..3].into_iter().map(|x| x.0).product();
    result
}

fn part2(path: &str) -> u32 {
    
    let mut id_map = HashMap::new();
    for line in read_to_string(path).unwrap().lines().map(|x| x.parse::<u32>().unwrap()) {
        let id_count = id_map.entry(line).or_insert(0);
        *id_count += 1;
    }
    let mut vector = id_map.into_iter().collect::<Vec<_>>();
    vector.sort_by(|x,y| x.1.cmp(&y.1));
    let result = vector[0..3].into_iter().map(|x| x.0).product();
    result
}