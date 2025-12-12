use std::fs;

fn main() {
    let content =
        fs::read_to_string("input.txt").expect("Something went wrong with reading the file");
    let parts: Vec<&str> = content.split("\n\n").collect();
    let ranges: Vec<&str> = parts[0].lines().collect();
    let nums: Vec<&str> = parts[1].lines().collect();
    let mut ids: u32 = 0;
    for n in nums {
        let number: u64 = n.parse().unwrap();
        for r in &ranges {
            if fits(r, number) {
                ids += 1;
                break;
            }
        }
    }
    println!("{}", ids);
}

fn fits(range_str: &str, number: u64) -> bool {
    let minmax: Vec<&str> = range_str.split("-").collect();
    minmax[0].parse::<u64>().unwrap() <= number && number <= minmax[1].parse::<u64>().unwrap()
}
