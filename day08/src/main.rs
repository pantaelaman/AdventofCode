use std::io::stdin;

use itertools::Itertools;

fn get_pass_password_word(seed: &str, start: usize, length: usize) -> String {
  fn get_char(seed: &str, pos: usize) -> char {
    if pos < seed.len() {
      return seed.chars().nth(pos).unwrap();
    }

    let level = {
      let n = pos - seed.len();
      ((8 * n + 1).isqrt() - 1) / 2
    };

    let level_start = {
      ((level * (level + 1)) / 2) + seed.len()
    };

    let offset_in = pos - level_start;
    let source_start = level;
    let source_pos = (level - offset_in) + source_start;
    get_char(seed, source_pos)
  }

  (start..start+length).map(|pos| get_char(seed, pos-1)).collect()
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let seed = lines[0].split(':').next_back().unwrap().trim();
  let (start, length) = lines[1..=2]
    .iter()
    .map(|line| {
      line
        .split(':')
        .next_back()
        .unwrap()
        .trim()
        .parse::<usize>()
        .unwrap()
    })
    .collect_tuple()
    .unwrap();

  let word = get_pass_password_word(seed, start, length);
  println!("Part 1: {word}");

  let word = get_pass_password_word(seed, start + 100000000000000, length);
  println!("Part 2: {word}");
}
