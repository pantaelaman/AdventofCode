use std::{
  collections::{BinaryHeap, HashMap},
  io::stdin,
};

use itertools::Itertools;

type Key = (usize, usize, Tool);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Region {
  Rocky,
  Wet,
  Narrow,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Tool {
  Neither,
  Torch,
  Gear,
}

impl Tool {
  fn is_fit_for_region(&self, region: Region) -> bool {
    matches!(
      (region, self),
      (Region::Rocky, Tool::Gear | Tool::Torch)
        | (Region::Wet, Tool::Gear | Tool::Neither)
        | (Region::Narrow, Tool::Torch | Tool::Neither)
    )
  }
}

#[derive(Debug, Clone, Copy)]
struct Sig {
  point: (usize, usize),
  tool: Tool,
  time: usize,
}

impl PartialEq for Sig {
  fn eq(&self, other: &Self) -> bool {
    self.cmp(other).is_eq()
  }
}
impl Eq for Sig {}
impl PartialOrd for Sig {
  fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
    Some(self.cmp(other))
  }
}
impl Ord for Sig {
  fn cmp(&self, other: &Self) -> std::cmp::Ordering {
    self.time.cmp(&other.time).reverse()
  }
}

fn get_el(
  table: &mut HashMap<(usize, usize), usize>,
  depth: usize,
  pt: (usize, usize),
) -> usize {
  if let Some(v) = table.get(&pt) {
    return *v;
  }

  let gi = match pt {
    (x, 0) => x * 16807,
    (0, y) => y * 48271,
    (x, y) => {
      get_el(table, depth, (x - 1, y)) * get_el(table, depth, (x, y - 1))
    }
  };

  let el = (gi + depth) % 20183;
  table.insert(pt, el);
  el
}

fn get_region(
  table: &mut HashMap<(usize, usize), usize>,
  depth: usize,
  pt: (usize, usize),
) -> Region {
  match get_el(table, depth, pt) % 3 {
    0 => Region::Rocky,
    1 => Region::Wet,
    2 => Region::Narrow,
    _ => unreachable!(),
  }
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let depth = lines[0]
    .split_whitespace()
    .nth(1)
    .unwrap()
    .parse::<usize>()
    .unwrap();
  let (tx, ty) = lines[1]
    .split_whitespace()
    .nth(1)
    .unwrap()
    .split(',')
    .map(|d| d.parse::<usize>().unwrap())
    .collect_tuple()
    .unwrap();

  let mut table = HashMap::new();
  table.insert((0, 0), 0);
  get_el(&mut table, depth, (tx, ty));
  table.insert((tx, ty), 0);

  let risk_level =
    table.values().map(|el| el % 3).sum::<usize>() - table[&(tx, ty)] % 3;
  println!("Part 1: {}", risk_level);

  let mut heap = BinaryHeap::new();
  heap.push(Sig {
    point: (0, 0),
    tool: Tool::Torch,
    time: 0,
  });
  let mut times: HashMap<Key, usize> = HashMap::new();
  let time_taken = loop {
    let Some(Sig {
      point: pt @ (x, y),
      tool,
      time,
    }) = heap.pop()
    else {
      panic!("no route found")
    };

    if times.contains_key(&(x, y, tool)) {
      continue;
    } else if (x, y, tool) == (tx, ty, Tool::Torch) {
      break time;
    }

    times.insert((x, y, tool), time);

    let true_neighbours = [(-1, 0), (1, 0), (0, -1), (0, 1)]
      .into_iter()
      .filter_map(|(dx, dy)| {
        Some((x.checked_add_signed(dx)?, y.checked_add_signed(dy)?))
      })
      .filter(|n| tool.is_fit_for_region(get_region(&mut table, depth, *n)))
      .map(|n| Sig {
        point: n,
        tool,
        time: time + 1,
      });
    heap.extend(true_neighbours);

    let tool_neighbour = match (get_region(&mut table, depth, pt), tool) {
      (Region::Rocky, Tool::Torch) => Tool::Gear,
      (Region::Rocky, Tool::Gear) => Tool::Torch,
      (Region::Wet, Tool::Gear) => Tool::Neither,
      (Region::Wet, Tool::Neither) => Tool::Gear,
      (Region::Narrow, Tool::Torch) => Tool::Neither,
      (Region::Narrow, Tool::Neither) => Tool::Torch,
      _ => unimplemented!(),
    };
    heap.push(Sig {
      point: pt,
      tool: tool_neighbour,
      time: time + 7,
    });
  };

  println!("Part 2: {}", time_taken);
}
