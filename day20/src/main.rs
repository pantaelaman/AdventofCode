use std::{
  collections::{BinaryHeap, HashMap, HashSet, VecDeque, hash_map}, fmt::Write, io::stdin,
};

use itertools::Itertools;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Dir {
  North,
  West,
  East,
  South,
}

impl Dir {
  fn as_ix(&self) -> usize {
    match self {
      Self::North => 0,
      Self::West => 1,
      Self::East => 2,
      Self::South => 3,
    }
  }

  fn reverse(self) -> Self {
    match self {
      Self::North => Self::South,
      Self::West => Self::East,
      Self::East => Self::West,
      Self::South => Self::North,
    }
  }
}

impl core::ops::Add<Dir> for (i32, i32) {
  type Output = Self;

  fn add(self, rhs: Dir) -> Self::Output {
    let (x, y) = self;
    match rhs {
      Dir::North => (x, y - 1),
      Dir::West => (x - 1, y),
      Dir::East => (x + 1, y),
      Dir::South => (x, y + 1),
    }
  }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PChar {
  Dir(Dir),
  Start,
  End,
  SGStart,
  SGEnd,
  Pipe,
}

impl core::fmt::Display for PChar {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    let c = match self {
      Self::Dir(Dir::North) => 'N',
      Self::Dir(Dir::West) => 'W',
      Self::Dir(Dir::East) => 'E',
      Self::Dir(Dir::South) => 'S',
      Self::Start => '^',
      Self::End => '$',
      Self::SGStart => '(',
      Self::SGEnd => ')',
      Self::Pipe => '|',
    };

    f.write_char(c)
  }
}

fn display_pattern(pattern: &[PChar]) -> impl core::fmt::Display {
  core::fmt::from_fn(move |f| {
    for pc in pattern {
      <PChar as core::fmt::Display>::fmt(pc, f)?;
    }
    Ok(())
  })
}

#[derive(Debug)]
struct InvalidPCharError(char);
impl TryFrom<char> for PChar {
  type Error = InvalidPCharError;
  fn try_from(value: char) -> Result<Self, Self::Error> {
    Ok(match value {
      'N' => Self::Dir(Dir::North),
      'W' => Self::Dir(Dir::West),
      'E' => Self::Dir(Dir::East),
      'S' => Self::Dir(Dir::South),
      '^' => Self::Start,
      '$' => Self::End,
      '(' => Self::SGStart,
      ')' => Self::SGEnd,
      '|' => Self::Pipe,
      c => return Err(InvalidPCharError(c)),
    })
  }
}

impl PChar {
  fn as_dir(&self) -> Option<Dir> {
    match self {
      Self::Dir(d) => Some(*d),
      _ => None,
    }
  }
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  let pattern: Vec<PChar> = lines[0]
    .chars()
    .map(<PChar as TryFrom<char>>::try_from)
    .try_collect()
    .unwrap();

  let mut map: HashMap<(i32, i32), [bool; 4]> = HashMap::new();

  try_pattern(&pattern[1..], (0, 0), &mut map);

  struct Sig {
    point: (i32, i32),
    dist: usize,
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
      self.dist.cmp(&other.dist).reverse()
    }
  }

  let mut dists: HashMap<(i32, i32), usize> = HashMap::new();
  let mut frontier: BinaryHeap<Sig> = BinaryHeap::new();
  frontier.push(Sig {
    point: (0, 0),
    dist: 0,
  });
  while let Some(Sig { point: head, dist }) = frontier.pop() {
    match dists.entry(head) {
      hash_map::Entry::Occupied(..) => continue,
      hash_map::Entry::Vacant(entry) => entry.insert_entry(dist),
    };

    let neighbours = [Dir::North, Dir::West, Dir::East, Dir::South]
      .into_iter()
      .filter(|dir| map[&head][dir.as_ix()])
      .map(|dir| head + dir);

    frontier.extend(neighbours.map(|n| Sig {
      point: n,
      dist: dist + 1,
    }));
  }

  let max_dist = dists.values().max().unwrap();
  println!("Part 1: {max_dist}");

  let n_long_dist = dists.values().filter(|v| **v >= 1000).count();
  println!("Part 2: {n_long_dist}");
}

fn try_pattern(
  pattern: &[PChar],
  mut pos: (i32, i32),
  map: &mut HashMap<(i32, i32), [bool; 4]>,
) -> (i32, i32) {
  let bound = pattern
    .iter()
    .take_while(|pchar| match pchar.as_dir() {
      Some(dir) => {
        map.entry(pos).or_default()[dir.as_ix()] = true;
        pos = pos + dir;
        map.entry(pos).or_default()[dir.reverse().as_ix()] = true;
        true
      }
      _ => false,
    })
    .count();

  match pattern.get(bound) {
    Some(PChar::Dir(..)) | Some(PChar::SGEnd) | Some(PChar::Pipe) => {
      unreachable!()
    }
    Some(PChar::Start) => unimplemented!(),
    Some(PChar::End) | None => {}
    Some(PChar::SGStart) => {
      let mut cursor = bound+1;
      let mut region_start = cursor;
      let mut heads = HashSet::new();

      loop {
        match pattern[cursor] {
          PChar::Dir(_) => {},
          PChar::Pipe => {
            heads.insert(try_pattern(&pattern[region_start..cursor], pos, map));
            region_start = cursor + 1;
          },
          PChar::SGStart => {
            cursor += (cursor+1..).scan(0, |lv, ix| {
              match pattern[ix] {
                PChar::SGEnd if *lv == 0 => return None,
                PChar::SGEnd => *lv -= 1,
                PChar::SGStart => *lv += 1,
                _ => {},
              }
              Some(ix)
            }).count() + 1;
            debug_assert!(matches!(pattern[cursor], PChar::SGEnd));
          }
          PChar::SGEnd => {
            heads.insert(try_pattern(&pattern[region_start..cursor], pos, map));
            break;
          },
          PChar::End => return pos,
          PChar::Start => unimplemented!(),
        }

        cursor += 1;
      }

      if pattern.len() > cursor + 1 {
        for head in heads {
          try_pattern(&pattern[cursor+1..], head, map);
        }
      }
    }
  }

  pos
}
