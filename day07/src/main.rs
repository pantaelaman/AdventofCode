use regex::regex;
use std::{
  collections::HashMap,
  io::stdin,
};
use z3::{Solver, ast::Real};

use itertools::Itertools;

fn ensure_const<'c, 'l, const N: usize>(
  consts: &'c mut HashMap<&'l str, (Real, Real)>,
  names: [&'l str; N],
) -> [&'c (Real, Real); N] {
  for name in &names {
    consts.entry(name).or_insert_with_key(|name| {
      (
        Real::new_const(format!("{name}.x")),
        Real::new_const(format!("{name}.y")),
      )
    });
  }

  core::array::from_fn(|i| &consts[names[i]])
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  let mut consts: HashMap<&str, (Real, Real)> = HashMap::new();
  let solver = Solver::new();
  for line in &lines {
    if let Some(caps) = regex![r"([A-Z]+) is at (\d+),(\d+)"].captures(line) {
      let name = caps.get(1).unwrap().as_str();
      let (x, y) = caps
        .iter()
        .skip(2)
        .map(|c| c.unwrap().as_str().parse::<i64>().unwrap())
        .collect_tuple()
        .unwrap();
      let [(vx, vy)] = ensure_const(&mut consts, [name]);
      solver.assert(vx.eq(Real::from_rational(x,1)));
      solver.assert(vy.eq(Real::from_rational(y,1)));
    } else if let Some(caps) =
      regex![r"([A-Z]+) is ((?:-|\+)\d+),((?:-|\+)\d+) from ([A-Z]+)"]
        .captures(line)
    {
      let name = caps.get(1).unwrap().as_str();
      let anchor = caps.get(4).unwrap().as_str();
      let (dx, dy) = caps
        .iter()
        .skip(2)
        .take(2)
        .map(|c| c.unwrap().as_str().parse::<i64>().unwrap())
        .collect_tuple()
        .unwrap();

      let [(vx, vy), (ax, ay)] = ensure_const(&mut consts, [name, anchor]);
      solver.assert(vx.eq(ax + Real::from_rational(dx, 1)));
      solver.assert(vy.eq(ay + Real::from_rational(dy, 1)));
    } else if let Some(caps) =
      regex![r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"].captures(line)
    {
      let (name, anchor1, anchor2) = caps
        .iter()
        .skip(1)
        .map(|c| c.unwrap().as_str())
        .collect_tuple()
        .unwrap();

      let [(vx, vy), (a1x, a1y), (a2x, a2y)] =
        ensure_const(&mut consts, [name, anchor1, anchor2]);
      solver.assert(vx.eq((a2x + a1x) * Real::from_rational(1, 2)));
      solver.assert(vy.eq((a2y + a1y) * Real::from_rational(1, 2)));
    } else {
      unimplemented!()
    };
  }

  let [(shovel_x, shovel_y)] = ensure_const(&mut consts, ["SHOVEL"]);
  for [shovel_x, shovel_y] in solver.solutions([shovel_x, shovel_y], true).take(1) {
    println!("Part 1: {},{}", shovel_x, shovel_y);
  }

  let [(x_x, x_y)] = ensure_const(&mut consts, ["X"]);
  for [x_x, x_y] in solver.solutions([x_x, x_y], true) {
    println!("Part 2: {},{}", x_x, x_y);
  }
}
