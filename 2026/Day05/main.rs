extern crate regex;

use regex::Regex;
use std::{collections::HashSet, fs::read_to_string};

#[derive(Debug, PartialEq, Copy, Clone)]
enum MicrowaveButton {
    Append(u64),
    Multiply(u64),
    Divide(u64),
    Replace { from: char, to: char },
    OctalTransform,
    Backspace,
}

fn main() {
    let test_1_result = part1("sampleInput.txt");
    println!(
        "Part 1 Test result: {}, passed: {}",
        test_1_result,
        test_1_result == 4268
    );

    println!("Part 1 result: {}", part1("input.txt"));

    let test_2_result = part2("sampleInput.txt");
    println!(
        "Part 2 Test result: {}, passed: {}",
        test_2_result,
        test_2_result == 35332647
    );
    println!("Part 2 result: {}", part2("input.txt"));
}

fn part1(path: &str) -> u64 {
    let mut value_set = HashSet::new();
    let keys: Vec<MicrowaveButton> = parse_microwave(&read_to_string(path).unwrap());
    let val_0 = 0;
    value_set.insert(val_0);
    for button_1 in &keys {
        let val_1 = press_button(val_0, *button_1);
        value_set.insert(val_1);
        for button_2 in &keys {
            let val_2 = press_button(val_1, *button_2);
            value_set.insert(val_2);
            for button_3 in &keys {
                let val_3 = press_button(val_2, *button_3);
                value_set.insert(val_3);
            }
        }
    }
    value_set.iter().sum()
}

fn part2(path: &str) -> u64 {
    let mut value_set = HashSet::new();
    let keys: Vec<MicrowaveButton> = parse_microwave(&read_to_string(path).unwrap());
    press_button_without_loop(0, MicrowaveButton::Backspace, &mut value_set, &keys);
    value_set.iter().sum()
}

fn press_button_without_loop(val_before: u64, button: MicrowaveButton, val_set: &mut HashSet<u64>, available_buttons: &Vec<MicrowaveButton>) {
    let new_val = press_button(val_before, button);
    if new_val > 9999 {return }
    let newly_added = val_set.insert(new_val);
    if newly_added {
        for button in available_buttons {
            press_button_without_loop(new_val, *button, val_set, &available_buttons);
        }
    }
}

fn press_button(val_before: u64,button: MicrowaveButton) -> u64 {
    match button {
        MicrowaveButton::Append(val) => {
            let mut str_val = val_before.to_string();
            str_val.push_str(&val.to_string());
            str_val.parse().unwrap()
        }
        MicrowaveButton::Multiply(val) =>
            val_before * val,
        MicrowaveButton::Divide(val) =>
            val_before / val,
        MicrowaveButton::Replace { from, to } =>
            val_before.to_string().replace(&from.to_string(), &to.to_string()).parse().unwrap(),
        MicrowaveButton::OctalTransform =>
            format!("{:o}",val_before).parse().unwrap(),
        MicrowaveButton::Backspace => {
            let mut str_val = val_before.to_string();
            str_val.pop();
            if str_val.len() == 0 {
                0
            } else {
                str_val.parse().unwrap()
            }
        }
    }
}

fn parse_microwave(string: &str) -> Vec<MicrowaveButton> {
    let mut result = Vec::new();
    let re = Regex::new(r"\[[^\]]+\]").unwrap();
    let re_app = Regex::new(r"\[(\d)\]").unwrap();
    let re_mul = Regex::new(r"\[\*(\d)\]").unwrap();
    let re_div = Regex::new(r"\[/(\d)\]").unwrap();
    let re_repl = Regex::new(r"\[(\d)->(\d)\]").unwrap();
    let re_oct = Regex::new(r"\[oct\]").unwrap();
    let re_backsp = Regex::new(r"\[bksp\]").unwrap();
    for mat in re.find_iter(string) {
        if let Some(inner_match) = re_app.captures(mat.as_str()) {
            result.push(MicrowaveButton::Append(
                inner_match.get(1).unwrap().as_str().parse().unwrap(),
            ))
        } else if let Some(inner_match) = re_mul.captures(mat.as_str()) {
            result.push(MicrowaveButton::Multiply(
                inner_match.get(1).unwrap().as_str().parse().unwrap(),
            ))
        } else if let Some(inner_match) = re_div.captures(mat.as_str()) {
            result.push(MicrowaveButton::Divide(
                inner_match.get(1).unwrap().as_str().parse().unwrap(),
            ))
        } else if let Some(inner_match) = re_repl.captures(mat.as_str()) {
            result.push(MicrowaveButton::Replace {
                from: inner_match.get(1).unwrap().as_str().parse().unwrap(),
                to: inner_match.get(2).unwrap().as_str().parse().unwrap(),
            })
        } else if re_oct.is_match(mat.as_str()) {
            result.push(MicrowaveButton::OctalTransform)
        } else if re_backsp.is_match(mat.as_str()) {
            result.push(MicrowaveButton::Backspace)
        }
    }
    result
}




