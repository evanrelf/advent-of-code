#!/usr/bin/env cargo +nightly -Zscript --quiet

---
[package]
edition = "2024"
---

use std::{error, io};

fn main() -> Result<(), Box<dyn error::Error>> {
    let input = io::read_to_string(io::stdin())?;
    let mut solution = 0;
    for range in input.split(',') {
        let Some((first_id, last_id)) = range.trim().split_once('-') else {
            break;
        };
        let first_id = first_id.parse::<usize>()?;
        let last_id = last_id.parse::<usize>()?;
        for id in first_id..=last_id {
            if !is_valid(id) {
                // eprintln!("{id}");
                solution += id;
            }
        }
    }
    println!("{solution}");
    Ok(())
}

fn is_valid(id: usize) -> bool {
    let id = id.to_string();
    let length = id.chars().count();
    length % 2 != 0 || id[..length / 2] != id[length / 2..]
}
