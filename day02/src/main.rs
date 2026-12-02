use std::io::stdin;

use itertools::Itertools;

fn calc_dist(steps: impl Iterator<Item = i32>) -> i32 {
  let mut dist = 0;
  for step in steps {
    if dist % 6 >= step {
      dist += 6;
    }
    dist += step - (dist % 6);
  }
  dist
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  // let contents = lines.join("\n");

  let mut mod_steps = lines[0]
    .chars()
    .map(|c| match c {
      'r' => 0i32,
      'o' => 1,
      'y' => 2,
      'g' => 3,
      'b' => 4,
      'v' => 5,
      _ => unreachable!(),
    })
    .collect_vec();

  println!("Part 1: {}", calc_dist(mod_steps.iter().copied()));

  mod_steps.sort_by_key(|step| 6 - (step + 5) % 6);

  println!("Part 2: {}", calc_dist(mod_steps.iter().copied()));
}
