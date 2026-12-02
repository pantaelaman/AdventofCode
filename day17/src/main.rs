use std::{
  collections::{HashSet, VecDeque},
  fmt::Write,
  io::stdin,
  range::RangeInclusive,
};

use itertools::Itertools;
use ndarray::{Array, Axis, Ix2};
use regex::Regex;

enum Direction {
  Vert,
  Hori,
}

#[derive(Default, Debug, Clone, Copy, PartialEq, Eq)]
enum Tile {
  #[default]
  Empty,
  Wall,
  StableWater,
  FlowingWater,
}

impl Tile {
  fn is_stable(&self) -> bool {
    match self {
      Self::Empty | Self::FlowingWater => false,
      Self::Wall | Self::StableWater => true,
    }
  }

  fn is_water(&self) -> bool {
    match self {
      Self::Empty | Self::Wall => false,
      Self::FlowingWater | Self::StableWater => true,
    }
  }
}

struct Region {
  pivot: i32,
  range: RangeInclusive<i32>,
  direction: Direction,
}

impl Region {
  fn extents(&self) -> (RangeInclusive<i32>, RangeInclusive<i32>) {
    match self.direction {
      Direction::Vert => ((self.pivot..=self.pivot).into(), self.range),
      Direction::Hori => (self.range, (self.pivot..=self.pivot).into()),
    }
  }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Arrow {
  Up,
  Left,
  Right,
  Down,
}

impl Arrow {
  fn reverse(self) -> Self {
    match self {
      Self::Up => Self::Down,
      Self::Left => Self::Right,
      Self::Right => Self::Left,
      Self::Down => Self::Up,
    }
  }
}

impl core::fmt::Debug for Arrow {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    write!(
      f,
      "{}",
      match (f.alternate(), self) {
        (true, Self::Up) => '↑',
        (true, Self::Left) => '←',
        (true, Self::Right) => '→',
        (true, Self::Down) => '↓',
        (false, Self::Up) => 'U',
        (false, Self::Left) => 'L',
        (false, Self::Right) => 'R',
        (false, Self::Down) => 'D',
      }
    )
  }
}

impl core::ops::Add<Arrow> for Ix2 {
  type Output = Ix2;

  fn add(self, rhs: Arrow) -> Self::Output {
    let (x, y) = match rhs {
      Arrow::Up => (0, -1),
      Arrow::Left => (-1, 0),
      Arrow::Right => (1, 0),
      Arrow::Down => (0, 1),
    };

    Ix2(
      self[0].wrapping_add_signed(x),
      self[1].wrapping_add_signed(y),
    )
  }
}

fn debug_cave(
  cave: &Array<Tile, Ix2>,
  size: usize,
  centre: usize,
) -> impl core::fmt::Debug {
  core::fmt::from_fn(move |f| {
    for lane in cave.lanes(Axis(0)) {
      let lane_size = lane.len();
      let skip_size = if lane_size <= size {
        0
      } else {
        centre - (size / 2)
      };

      for tile in lane.into_iter().skip(skip_size).take(size) {
        f.write_char(match tile {
          Tile::Empty => '.',
          Tile::Wall => '#',
          Tile::StableWater => '~',
          Tile::FlowingWater => '|',
        })?;
      }
      writeln!(f)?;
    }
    Ok(())
  })
}

fn main() {
  let line_regex = Regex::new(r"([xy])=(\d+), [xy]=(\d+)\.\.(\d+)").unwrap();
  let regions = stdin()
    .lines()
    .map(|line| {
      let line = line.unwrap();
      let caps = line_regex.captures(&line).unwrap();
      let direction = match caps.get(1).unwrap().as_str() {
        "x" => Direction::Vert,
        "y" => Direction::Hori,
        _ => unreachable!(),
      };
      let (pivot, start, end) = caps
        .iter()
        .skip(2)
        .map(|m| m.unwrap().as_str().parse::<i32>().unwrap())
        .collect_tuple()
        .unwrap();

      Region {
        pivot,
        range: (start..=end).into(),
        direction,
      }
    })
    .collect_vec();

  let (x_range, y_range): (RangeInclusive<i32>, RangeInclusive<i32>) = {
    let (x, y) = regions
      .iter()
      .map(Region::extents)
      .reduce(|(lx, ly), (rx, ry)| {
        (
          (lx.start.min(rx.start)..=lx.last.max(rx.last)).into(),
          (ly.start.min(ry.start)..=ly.last.max(ry.last)).into(),
        )
      })
      .unwrap();

    ((x.start - 1..=x.last + 1).into(), (y.start..=y.last).into())
  };

  let translate_point = |(x, y): (i32, i32)| -> Ix2 {
    Ix2((x - x_range.start) as usize, (y - y_range.start) as usize)
  };

  let shape = Ix2(x_range.iter().count(), y_range.iter().count());

  let mut cave: Array<Tile, Ix2> = {
    let mut cave = Array::default(shape);

    for region in regions {
      let (xr, yr) = region.extents();
      for pt in xr.iter().cartesian_product(yr.iter()) {
        cave[translate_point(pt)] = Tile::Wall;
      }
    }

    cave
  };

  let in_bounds = |pt: &Ix2| -> bool { pt[0] < shape[0] && pt[1] < shape[1] };

  //println!("{:?}", debug_cave(&cave));

  let start = translate_point((500, y_range.start));
  do_down(&mut cave, start, &in_bounds);

  //println!("{:?}", debug_cave(&cave, 160, start[0]));

  let n_water = cave.iter().filter(|el| el.is_water()).count();
  println!("Part 1: {n_water}");

  let n_stable = cave.iter().filter(|el| **el == Tile::StableWater).count();
  println!("Part 2: {n_stable}");
}

fn do_down(
  cave: &mut Array<Tile, Ix2>,
  base: Ix2,
  in_bounds: &impl Fn(&Ix2) -> bool,
) {
  if cave[base].is_water() {
    return;
  }

  cave[base] = Tile::FlowingWater;

  let down = base + Arrow::Down;
  if !in_bounds(&down) {
    return;
  }

  // println!("↓ Down {base:?} ↓\n{:?}", debug_cave(cave, 160, 500));

  if cave[down].is_stable() {
    do_spread(cave, base, in_bounds)
  } else {
    do_down(cave, down, in_bounds)
  }
}

fn do_spread(
  cave: &mut Array<Tile, Ix2>,
  base: Ix2,
  in_bounds: &impl Fn(&Ix2) -> bool,
) {
  let (mut spill_left, mut spill_right) = (false, false);
  cave[base] = Tile::StableWater;

  let (mut lextent, mut rextent) = (base[0], base[0]);
  for (spilled, extent, arr) in [
    (&mut spill_left, &mut lextent, Arrow::Left),
    (&mut spill_right, &mut rextent, Arrow::Right),
  ] {
    itertools::iterate(base, |pt| *pt + arr)
      .skip(1)
      .take_while(|pt| {
        debug_assert!(in_bounds(pt));
        if cave[*pt] == Tile::Wall {
          return false;
        }

        *extent = pt[0];

        cave[*pt] = Tile::StableWater;
        let down = *pt + Arrow::Down;
        match cave[down] {
          Tile::Empty => {
            *spilled = true;
            false
          }
          Tile::FlowingWater => {
            // flow into lower flowing water
            false
          }
          Tile::Wall | Tile::StableWater => {
            // continue if we're still supported
            true
          }
        }
      })
      .count();
  }

  if spill_left || spill_right {
    for x in lextent..=rextent {
      cave[Ix2(x, base[1])] = Tile::FlowingWater;
    }
    // println!(
    //   "← Spread (spilled) {base:?} →\n{:?}",
    //   debug_cave(cave, 160, 500)
    // );
    if spill_left {
      do_down(cave, Ix2(lextent, base[1] + 1), in_bounds);
    }
    if spill_right {
      do_down(cave, Ix2(rextent, base[1] + 1), in_bounds);
    }
  } else {
    // println!(
    //   "← Spread (stable) {base:?} →\n{:?}",
    //   debug_cave(cave, 160, 500)
    // );
    let up = base + Arrow::Up;
    debug_assert!(in_bounds(&up));
    do_spread(cave, up, in_bounds)
  }
}
