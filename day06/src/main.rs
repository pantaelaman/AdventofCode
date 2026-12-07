use std::{collections::HashMap, io::stdin};

use itertools::Itertools;
use nalgebra::Matrix2;
use ndarray::{Array, Ix2};

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  // let contents = lines.join("\n");
  let mut graph: HashMap<i32, Vec<i32>> = HashMap::new();
  for line in lines {
    let (from, tos) = line.split_once('-').unwrap();
    let from = from.parse::<i32>().unwrap();
    for to in tos.split(',').map(|n| n.parse::<i32>().unwrap()) {
      let from_set = graph.entry(from).or_default();
      if !from_set.contains(&to) {
        from_set.push(to);
      }
      let to_set = graph.entry(to).or_default();
      if !to_set.contains(&from) {
        to_set.push(from);
      }
    }
  }

  let size = graph.len().isqrt();
  println!("Graph size: {size}");
  let corners = graph
    .iter()
    .filter_map(|(from, tos)| (tos.len() == 2).then_some(from))
    .collect_array::<4>()
    .expect("non-square input");
  println!("Corners: {corners:?}");

  let mut grid: Array<i32, Ix2> = Array::default((size, size));
  grid[(0, 0)] = *corners[0];
  grid[(1, 0)] = graph[corners[0]][0];
  grid[(0, 1)] = graph[corners[0]][1];
  // fills the top edge of a grid
  for i in 1..size - 1 {
    for (prev, cur, next) in [
      ((i - 1, 0), (i, 0), (i + 1, 0)),
      ((0, i - 1), (0, i), (0, i + 1)),
    ] {
      let from = grid[cur];
      let next_edge = graph[&from]
        .iter()
        .copied()
        .find(|n| grid[prev] != *n && graph[n].len() < 4)
        .expect("improper input graph");
      grid[next] = next_edge;
    }
  }

  for (x, y) in (1..size).cartesian_product(1..size) {
    let n1 = grid[(x - 1, y)];
    let n2 = grid[(x, y - 1)];
    let o = grid[(x - 1, y - 1)];
    let c = graph[&n1]
      .iter()
      .copied()
      .find(|n| graph[&n2].contains(n) && *n != o)
      .expect("improper input graph");
    grid[(x, y)] = c;
  }

  println!("Part 1: {}", grid[(size / 2, size / 2)]);

  let [cg,ig,jg,tg] = core::array::from_fn(|i| {
    let (x,y) = grid
      .indexed_iter().find_map(|(p,n)| (*n == [1,2,3,2026][i]).then_some(p))
      .unwrap();
    nalgebra::vector![x,y].cast::<f64>()
  });

  let cr = nalgebra::vector![47,30].cast::<f64>();
  let ir = nalgebra::vector![29,59].cast::<f64>();
  let jr = nalgebra::vector![56,35].cast::<f64>();

  let s2g = Matrix2::from_columns(&[ig - cg, jg - cg]);
  let g2s = s2g.try_inverse().unwrap();
  let s2r = Matrix2::from_columns(&[ir - cr, jr - cr]);

  print!("Part 2: {}", s2r * g2s * (tg - cg) + cr);
}
