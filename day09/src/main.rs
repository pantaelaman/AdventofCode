use std::{fmt::Write, io::stdin};

use itertools::Itertools;
use ndarray::{Array, Axis, Ix2};

type Neighbours = [Edge; 4];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Trace {
  neighbours: Neighbours,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Edge {
  Disj,
  Unkn,
  Conn,
}

impl core::ops::BitAndAssign for Edge {
  fn bitand_assign(&mut self, rhs: Self) {
    *self = match rhs {
      Edge::Conn => Edge::Conn,
      Edge::Disj => Edge::Disj,
      Edge::Unkn => *self,
    };
  }
}

impl Trace {
  // UP LEFT RIGHT DOWN
  const DISTS: [(isize, isize); 4] = [(0, -1), (-1, 0), (1, 0), (0, 1)];
  const UP: usize = 0;
  const LEFT: usize = 1;
  const RIGHT: usize = 2;
  const DOWN: usize = 3;
  const NEIGHBOURS: [usize; 4] =
    [Self::UP, Self::LEFT, Self::RIGHT, Self::DOWN];
  const OPPS: [usize; 4] = [Self::DOWN, Self::RIGHT, Self::LEFT, Self::UP];

  const UTOD: Neighbours = [Edge::Conn, Edge::Disj, Edge::Disj, Edge::Conn];
  const LTOR: Neighbours = [Edge::Disj, Edge::Conn, Edge::Conn, Edge::Disj];
  const RTOD: Neighbours = [Edge::Disj, Edge::Disj, Edge::Conn, Edge::Conn];
  const LTOD: Neighbours = [Edge::Disj, Edge::Conn, Edge::Disj, Edge::Conn];
  const UTOR: Neighbours = [Edge::Conn, Edge::Disj, Edge::Conn, Edge::Disj];
  const UTOL: Neighbours = [Edge::Conn, Edge::Conn, Edge::Disj, Edge::Disj];
  const OBST: Neighbours = [Edge::Disj; 4];
  const UNKN: Neighbours = [Edge::Unkn; 4];

  fn is_solved(&self) -> bool {
    self
      .neighbours
      .iter()
      .find(|v| matches!(**v, Edge::Unkn))
      .is_none()
  }

  fn unknown() -> Self {
    Self {
      neighbours: Self::UNKN,
    }
  }

  fn reduce(&mut self) {
    let (mut disjs, mut conns) = (0, 0);
    for n in &self.neighbours {
      match n {
        Edge::Disj => disjs += 1,
        Edge::Unkn => {}
        Edge::Conn => conns += 1,
      }
    }

    if disjs == 2 {
      self.neighbours.iter_mut().for_each(|n| {
        *n = match *n {
          Edge::Disj => Edge::Disj,
          _ => Edge::Conn,
        }
      });
    } else if conns == 2 {
      self.neighbours.iter_mut().for_each(|n| {
        *n = match *n {
          Edge::Conn => Edge::Conn,
          _ => Edge::Disj,
        }
      })
    }
  }

  fn print_time(&self, (x, y): (usize, usize)) -> usize {
    let time = match self.as_char() {
      '|' => 2,
      '-' => 3,
      'F' => 5,
      '7' => 7,
      'L' => 11,
      'J' => 13,
      _ => 0,
    };

    time * (1 + y + 1000 * x)
  }

  fn as_char(&self) -> char {
    match core::array::from_fn(|i| {
      matches!(self.neighbours[i], Edge::Unkn | Edge::Conn)
    }) {
      [true, false, false, true] => '|',
      [false, true, true, false] => '-',
      [false, false, true, true] => 'F',
      [false, true, false, true] => '7',
      [true, false, true, false] => 'L',
      [true, true, false, false] => 'J',
      [false, false, false, false] => '#',
      [true, true, true, false] => '⊥',
      [true, true, false, true] => '⊣',
      [true, false, true, true] => '⊢',
      [false, true, true, true] => '⊤',
      [true, true, true, true] => '.',
      _ => '*',
    }
  }
}

impl Default for Trace {
  fn default() -> Self {
    Self::unknown()
  }
}

fn debug_map(traces: &Array<Trace, Ix2>) -> impl core::fmt::Debug {
  core::fmt::from_fn(|f| {
    for lane in traces.lanes(Axis(0)) {
      for trace in lane {
        f.write_char(trace.as_char())?;
      }
      writeln!(f)?;
    }
    Ok(())
  })
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  // let contents = lines.join("\n");

  let size @ (width, height) = (lines[0].len(), lines.len());
  let mut map: Array<Trace, Ix2> = Array::from_shape_fn(size, |(x, y)| {
    let obsts = [y != 0, x != 0, x + 1 != width, y + 1 != height];
    Trace {
      neighbours: core::array::from_fn(|i| {
        if obsts[i] { Edge::Unkn } else { Edge::Disj }
      }),
    }
  });

  for (y, line) in lines.iter().enumerate() {
    for (x, c) in line.chars().enumerate() {
      map[(x, y)].neighbours = match c {
        '#' => Trace::OBST,
        '|' => Trace::UTOD,
        '-' => Trace::LTOR,
        'F' => Trace::RTOD,
        '7' => Trace::LTOD,
        'L' => Trace::UTOR,
        'J' => Trace::UTOL,
        '.' => continue,
        _ => unimplemented!(),
      };
    }
  }

  loop {
    let mut updated = false;

    for pt @ (x, y) in (0..width).cartesian_product(0..height) {
      if map[pt].is_solved() {
        continue;
      }

      let old_neighbours = map[pt];

      for i in Trace::NEIGHBOURS {
        let (dx, dy) = Trace::DISTS[i];
        let npt @ (nx, ny) =
          (x.wrapping_add_signed(dx), y.wrapping_add_signed(dy));

        if nx < width && ny < height {
          let mask = map[npt].neighbours[Trace::OPPS[i]];
          map[pt].neighbours[i] &= mask;
        }
      }
      map[pt].reduce();

      updated |= map[pt] != old_neighbours;
    }

    if !updated {
      break;
    }
  }

  println!("{:?}", debug_map(&map));

  let total_time = map
    .indexed_iter()
    .map(|(pt, trace)| trace.print_time(pt))
    .sum::<usize>();
  println!("Part 1: {total_time}");

  loop {
    let mut updated = false;

    for pt @ (x, y) in (0..width).cartesian_product(0..height) {
      if map[pt].is_solved() {
        continue;
      }

      let old_neighbours = map[pt];

      for i in Trace::NEIGHBOURS {
        let (dx, dy) = Trace::DISTS[i];
        let npt @ (nx, ny) =
          (x.wrapping_add_signed(dx), y.wrapping_add_signed(dy));

        if nx < width && ny < height {
          let mask = map[npt].neighbours[Trace::OPPS[i]];
          map[pt].neighbours[i] &= mask;
        }
      }
      map[pt].reduce();

      if !map[pt].is_solved()
        && let Some(mut i) = map[pt]
          .neighbours
          .iter()
          .position(|e| matches!(e, Edge::Conn))
      {
        // the fun new rule
        let mut spt = pt;
        loop {
          let (sx, sy) = spt;
          let (dx, dy) = Trace::DISTS[i];
          spt = (sx.wrapping_add_signed(dx), sy.wrapping_add_signed(dy));
          let (sx, sy) = spt;
          if let Some(ni) =
            map[spt].neighbours.iter().enumerate().position(|(ni, n)| {
              matches!(n, Edge::Conn) && ni != Trace::OPPS[i]
            })
          {
            i = ni;
          } else {
            // is unsolved
            // do checks
            let d = (
              sx.checked_signed_diff(x).unwrap(),
              sy.checked_signed_diff(y).unwrap(),
            );
            if let Some(i) = Trace::DISTS.into_iter().position(|v| d == v) {
              map[pt].neighbours[i] = Edge::Disj;
              map[spt].neighbours[Trace::OPPS[i]] = Edge::Disj;
              map[pt].reduce();
              map[spt].reduce();
            }
            break;
          }
        }
      }

      updated |= map[pt] != old_neighbours;
    }

    if !updated {
      break;
    }
  }

  println!("\n{:?}", debug_map(&map));

  let total_time = map
    .indexed_iter()
    .map(|(pt, trace)| trace.print_time(pt))
    .sum::<usize>();
  println!("Part 2: {total_time}");
}
