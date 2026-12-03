use std::{collections::HashSet, io::stdin};

use itertools::Itertools;

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let mut trees: HashSet<(usize, usize)> = HashSet::new();
  for (y, line) in lines.iter().enumerate() {
    for (x, c) in line.chars().enumerate() {
      match c {
        '#' => {
          trees.insert((x, y));
        }
        '.' => {}
        _ => unimplemented!(),
      }
    }
  }

  let (n_squares, n_rot_squares) = trees
    .iter()
    .array_combinations::<2>()
    .filter_map(|[(ax, ay), (bx, by)]| {
      ((ax < bx && ay < by) || (ax > bx && ay > by) || (ax == bx))
        .then_some(((ax.min(bx), ay.min(by)), (ax.max(bx), ay.max(by))))
    })
    .fold(
      (0, 0),
      |(mut n_squares, mut n_rot_squares), ((ax, ay), (bx, by))| {
        let dx = bx - ax;
        let dy = by - ay;

        if (ax + bx + dy) % 2 != 0 || ax + bx < dy || ay + by < dx {
          return (n_squares, n_rot_squares);
        }

        let c1 = ((ax + bx + dy) / 2, (ay + by - dx) / 2);
        let c2 = ((ax + bx - dy) / 2, (ay + by + dx) / 2);

        if trees.contains(&c1) && trees.contains(&c2) {
          if dx == dy {
            n_squares += 1;
          }
          n_rot_squares += 1;
        }

        (n_squares, n_rot_squares)
      },
    );
  println!("Part 1: {}", n_squares);
  println!("Part 2: {}", n_rot_squares);
}
