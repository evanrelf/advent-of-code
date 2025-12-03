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
    let factors = (1..length).into_iter().filter(|n| length % n == 0);
    'factor: for factor in factors {
        let chunks = &mut id.as_bytes().chunks(factor);
        let Some(prev_chunk) = chunks.next() else {
            unreachable!();
        };
        for chunk in chunks {
            if chunk != prev_chunk {
                continue 'factor;
            }
        }
        return false;
    }
    true
}
