use std::fs::read_to_string;
use ForestObject::Ground;
use ForestObject::Tree;

#[derive(Debug)]
#[derive(PartialEq)]
enum ForestObject {
    Tree,
    Ground,
}

fn main() {
    println!("Part 1 Test result: {}", part1("sampleInput.txt"));
    println!("Part 1 result: {}", part1("input.txt"));
    println!("Part 2 Test result: {}", part2("sampleInput.txt"));
    println!("Part 2 result: {}", part2("input.txt"));
}

fn part1(path: &str) -> u32 {
    let mut forest_map = Vec::new();
    let mut max_i = 0;
    let mut max_j = 0;
    let mut result = 0;
    for (i, line) in read_to_string(path).unwrap().lines().enumerate() {
        forest_map.push(Vec::new());
        for (j, object) in line.chars().map(|x| parse_object(x)).enumerate() {
            forest_map[i].push(object);
            max_j = j;
        }
        max_i = i;
    }
    for i in 0..max_i {
        for j in 0..max_j {
            if forest_map[i][j] == Tree {
                let mut k = 1;
                while j + k <= max_j && i + k <= max_i {
                    if forest_map[i + k][j] == Tree
                        && forest_map[i][j + k] == Tree
                        && forest_map[i + k][j + k] == Tree
                    {
                        result += 1;
                    }
                    k += 1;
                }
            }
        }
    }
    result
}

fn part2(path: &str) -> u32 {
    let mut forest_map = Vec::new();
    let mut max_i = 0;
    let mut max_j = 0;
    let mut result = 0;
    let empty_vector = Vec::new();
    for (i, line) in read_to_string(path).unwrap().lines().enumerate() {
        forest_map.push(Vec::new());
        for (j, object) in line.chars().map(|x| parse_object(x)).enumerate() {
            forest_map[i].push(object);
            max_j = j;
        }
        max_i = i;
    }
    for i in 0..max_i {
        for j in 0..max_j {
            if forest_map[i][j] == Tree {
                let mut k = 1;
                while j + k <= max_j{
                    let mut l = 0;
                    while i + l <= max_i{
                        if  j + k >= l && j >= l
                            && forest_map.get(i + l).unwrap_or(&empty_vector).get(j + k) == Some(&Tree)
                            && forest_map.get(i + l + k).unwrap_or(&empty_vector).get(j + k - l) == Some(&Tree)
                            && forest_map.get(i + k).unwrap_or(&empty_vector).get(j - l) == Some(&Tree){
                                result += 1
                            }

                        l += 1;
                    }
                    k += 1;
                }
            }
        }
    }
    result
}

fn parse_object(obj: char) -> ForestObject {
    match obj {
        '.' => return Ground,
        '#' => return Tree,
        _ => panic!("Unexpected character"),
    }
}

