use std::{collections::HashMap, io::stdin};

use itertools::Itertools;
use ndarray::{Array, Ix2};

#[derive(Default, Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Acre {
  #[default]
  Open,
  Treed,
  Lumberyard,
}

type Map = Array<Acre, Ix2>;

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let shape = Ix2(lines[0].len(), lines.len());
  let mut map: Map = Map::default(shape);
  let mut state_cache: HashMap<Map, usize> = HashMap::new();

  for (y, line) in lines.iter().enumerate() {
    for (x, c) in line.chars().enumerate() {
      map[(x, y)] = match c {
        '.' => Acre::Open,
        '|' => Acre::Treed,
        '#' => Acre::Lumberyard,
        _ => unimplemented!(),
      };
    }
  }

  let in_bounds =
    |(x, y): &(usize, usize)| -> bool { *x < shape[0] && *y < shape[1] };

  fn count_trly((tr, ly): (usize, usize), acre: &Acre) -> (usize, usize) {
    match acre {
      Acre::Treed => (tr + 1, ly),
      Acre::Lumberyard => (tr, ly + 1),
      _ => (tr, ly),
    }
  }

  fn answer(map: &Map) -> usize {
    let (tr, ly) = map.iter().fold((0, 0), count_trly);
    tr * ly
  }

  const SIM_TARGET: usize = 1000000000;
  let mut next_map: Map = Map::default(shape);
  let mut upper_bound = None;
  let mut round = 0;
  while round < upper_bound.unwrap_or(SIM_TARGET)  {
    for (pt @ (x, y), acre) in map.indexed_iter() {
      let (trees, lumberyards) = (-1..=1)
        .cartesian_product(-1..=1)
        .map(|(ox, oy)| (x.wrapping_add_signed(ox), y.wrapping_add_signed(oy)))
        .filter(|n| in_bounds(n) && pt != *n)
        .map(|n| &map[n])
        .fold((0, 0), count_trly);

      next_map[pt] = match *acre {
        Acre::Open if trees >= 3 => Acre::Treed,
        Acre::Treed if lumberyards >= 3 => Acre::Lumberyard,
        Acre::Lumberyard if lumberyards == 0 || trees == 0 => Acre::Open,
        acre => acre,
      };
    }

    core::mem::swap(&mut map, &mut next_map);

    if round == 9 {
      println!("Part 1: {}", answer(&map));
    }

    if upper_bound.is_none() && let Some(old) = state_cache.insert(next_map.clone(), round) {
      let cycle_len = round - old;
      println!("found cycle at {} from {} (length {})", round, old, round - old);
      upper_bound = Some(round + (SIM_TARGET - round) % cycle_len);
    }

    round += 1;
  }

  println!("Part 2: {}", answer(&map));
}
