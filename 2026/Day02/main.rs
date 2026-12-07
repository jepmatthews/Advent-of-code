use std::fs::read_to_string;
use std::collections::HashMap;

fn main() {
    println!("Part 1 Test1 result: {}", part1("sampleInput1.txt"));
    println!("Part 1 Test2 result: {}", part1("sampleInput2.txt"));
    println!("Part 1 Test3 result: {}", part1("sampleInput3.txt"));
    println!("Part 1 result: {}", part1("input.txt"));
    println!("Part 2 Test1 result: {}", part2("sampleInput4.txt"));
    println!("Part 2 Test2 result: {}", part2("sampleInput5.txt"));
    println!("Part 2 Test3 result: {}", part2("sampleInput6.txt"));
    println!("Part 2 result: {}", part2("input.txt"));
}

fn part1(path: &str) -> i32 {
    let mut position: i32 = 0;
    let mut next_position;
    let mut result = 0;
    for char in read_to_string(path).unwrap().chars() {
        next_position = parse_colour(char);
        if next_position == position {
            result += 6;
        } else {
            result += (next_position - position).rem_euclid(6);
        }
        position = next_position
    }
    result
}

fn part2(path: &str) -> i32 {

    let mut colour_map = HashMap::new();
    let mut position = 0;
    let mut next_position;
    let mut result = 0;
    for char in read_to_string(path).unwrap().chars(){
        let colour_count = colour_map.entry(char).or_insert(0);
        *colour_count += 1;
    }
    let mut vector = colour_map.into_iter().collect::<Vec<_>>();
    vector.sort_by(|x,y| parse_colour(y.0).cmp(&parse_colour(x.0)));
    for colour in vector {
        next_position = parse_colour(colour.0);
        if colour.0 == 'r' {
            result += 6
        } else {
            result += (next_position - position).rem_euclid(6);    
        }
        result += (colour.1 - 1) * 6;
        position = next_position;
    }
    result
}

fn parse_colour(ch: char) -> i32 {
    match ch {
        'r' => return 6,
        'o' => return 1,
        'y' => return 2,
        'g' => return 3,
        'b' => return 4,
        'v' => return 5,
        _ => panic!("Unexpected character"),
    }
}
