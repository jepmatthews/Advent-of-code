use std::convert::TryInto;
use std::fs::read_to_string;

fn main() {
    let test_1_result = part1("sampleInput.txt");
    println!(
        "Part 1 Test result: {}, passed: {}",
        test_1_result,
        test_1_result == 16
    );

    println!("Part 1 result: {}", part1("input.txt"));

    let test_2_result = part2("sampleInput1.txt");
    println!(
        "Part 2 Test result: {}, passed: {}",
        test_2_result,
        test_2_result == 16
    );
    println!("Part 2 result: {}", part2("input.txt"));
}

fn part1(path: &str) -> u32 {
    let mut result = 0;
    for line in read_to_string(path).unwrap().lines() {
        result += get_min_instruction_length(line)
    }
    result
}

fn part2(path: &str) -> u32 {
    let mut string = read_to_string(path).unwrap();
    string.retain(|c| !c.is_whitespace());
    get_min_instruction_length(&string)
}

fn get_min_instruction_length(bar: &str) -> u32 {
    let mut valid_length = true;
    let mut instruction_length = 0;
    for n in 1..bar.len() {
        valid_length = true;
        'm_loop: for m in 0..n {
            let mut instruction_char = '?';
            for o in (m..bar.len()).step_by(n) {
                let character = bar.chars().nth(o).unwrap();
                if character != '?' {
                    if instruction_char == '?' {
                        instruction_char = character;
                    } else if character != instruction_char {
                        valid_length = false;
                        break 'm_loop;
                    }
                }
            }
        }
        if valid_length {
            instruction_length = n;
            break;
        }
    }
    if valid_length {
        return instruction_length.try_into().unwrap();
    }
    bar.len().try_into().unwrap()
}
