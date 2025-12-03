#!/usr/bin/env cargo +nightly -Zscript --quiet

---
[package]
edition = "2024"
---

use std::{error, io};

fn main() -> Result<(), Box<dyn error::Error>> {
    let mut pointing_at = 50i16;
    let mut zero_count = 0;
    // eprintln!("\tp={pointing_at}\tz={zero_count}");
    for line in io::stdin().lines() {
        let line = line?;
        let direction = &line[0..1];
        let distance = &line[1..].parse()?;
        match direction {
            "L" => {
                if pointing_at == 0 {
                    zero_count -= 1;
                }
                zero_count += ((100 - pointing_at) + distance) / 100;
                pointing_at = (pointing_at - distance).rem_euclid(100);
            }
            "R" => {
                zero_count += (pointing_at + distance) / 100;
                pointing_at = (pointing_at + distance).rem_euclid(100);
            }
            _ => unreachable!(),
        }
        // eprintln!("{line}\tp={pointing_at}\tz={zero_count}");
    }
    println!("{zero_count}");
    Ok(())
}
