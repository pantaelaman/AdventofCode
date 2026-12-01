use std::{collections::HashMap, io::stdin};

use itertools::Itertools;

fn main() {
  let ids = stdin().lines().map(|line| {
    line.unwrap().parse::<u32>().unwrap()
  }).collect_vec();

  let histogram: HashMap<u32, usize> = ids.iter().fold(HashMap::new(), |mut hist, key| {
    *hist.entry(*key).or_default() += 1;
    hist
  });

  let sorted = histogram.iter().sorted_by_key(|(_, v)| *v).map(|(k, _)| *k).collect_vec();
  println!("Part 1: {}", sorted[sorted.len()-3..].iter().product::<u32>());
  println!("Part 2: {}", sorted[..3].iter().product::<u32>());
}
