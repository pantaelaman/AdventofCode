use std::{
  cmp::Ordering,
  collections::{BTreeMap, BinaryHeap, HashSet},
  fmt::Write,
  io::stdin,
};

use itertools::{EitherOrBoth, Itertools};
use ndarray::{Array, Axis, Ix2, Shape};

#[derive(Debug, Clone, Copy)]
#[repr(transparent)]
struct ReadingOrder<T>(T);

impl<T: PartialEq> PartialEq for ReadingOrder<T> {
  fn eq(&self, other: &Self) -> bool {
    self.0.eq(&other.0)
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

fn debug_arrowfield(
  arrows: &Array<Option<Arrow>, Ix2>,
) -> impl core::fmt::Debug + use<'_> {
  core::fmt::from_fn(|f| {
    for row in arrows.lanes(Axis(0)) {
      for arrow in row {
        match arrow {
          Some(a) => write!(f, "{:#?}", a)?,
          None => write!(f, ".")?,
        }
      }
      writeln!(f)?;
    }
    Ok(())
  })
}

fn debug_map<'a>(
  empties: &'a HashSet<Ix2>,
  elves: &'a FactionWarriors,
  goblins: &'a FactionWarriors,
  (width, height): (usize, usize),
) -> impl core::fmt::Debug + use<'a> {
  core::fmt::from_fn(move |f| {
    for y in 0..height {
      for x in 0..width {
        let ix = Ix2(x, y);
        let ro = ReadingOrder(ix);
        f.write_char({
          if !empties.contains(&ix) {
            '#'
          } else {
            match (elves.contains_key(&ro), goblins.contains_key(&ro)) {
              (false, false) => '.',
              (true, false) => 'E',
              (false, true) => 'G',
              (true, true) => unreachable!(),
            }
          }
        })?;
      }
      writeln!(f)?;
    }

    Ok(())
  })
}

impl Arrow {
  const READING_ORDER: [Arrow; 4] =
    [Self::Up, Self::Left, Self::Right, Self::Down];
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

impl<T: Eq> Eq for ReadingOrder<T> {}

impl PartialOrd for ReadingOrder<Ix2> {
  fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
    Some(self.cmp(other))
  }
}

impl Ord for ReadingOrder<Ix2> {
  fn cmp(&self, other: &Self) -> std::cmp::Ordering {
    self.0[1].cmp(&other.0[1]).then(self.0[0].cmp(&other.0[0]))
  }
}

type FactionWarriors = BTreeMap<ReadingOrder<Ix2>, u32>;

fn neighbours(point: Ix2) -> impl Iterator<Item = Ix2> {
  Arrow::READING_ORDER
    .iter()
    .copied()
    .map(move |arrow| point + arrow)
}

#[derive(Clone, PartialEq, Eq)]
struct Sig {
  weight: u32,
  point: Ix2,
  direction: Option<Arrow>,
}
impl PartialOrd for Sig {
  fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
    Some(self.cmp(other))
  }
}
impl Ord for Sig {
  fn cmp(&self, other: &Self) -> Ordering {
    (self
      .weight
      .cmp(&other.weight)
      .then(ReadingOrder(self.point).cmp(&ReadingOrder(other.point))))
    .reverse()
  }
}

const STARTING_HP: u32 = 200;

fn run_game<'game>(
  empties: &'game HashSet<Ix2>,
  mut goblins: &'game mut FactionWarriors,
  mut elves: &'game mut FactionWarriors,
  shape: Shape<Ix2>,
  goblin_ap: u32,
  elf_ap: u32,
) -> u32 {
  let (width, height) = (shape.raw_dim()[0], shape.raw_dim()[1]);

  let mut rounds_completed = 0;
  'rounds: loop {
    let mut turn_queue = goblins
      .keys()
      .rev()
      .copied()
      .merge_join_by(elves.keys().rev().copied(), |a, b| a.cmp(b).reverse())
      .collect_vec();

    // println!("queue: {:?}", turn_queue);

    while let Some(unit_key) = turn_queue.pop() {
      // if rounds_completed == INVESTIGATE_ROUND {
      //   println!(
      //     "-- mid round 23 --\n{:?}",
      //     debug_map(&empties, &elves, &goblins, (width, height))
      //   );
      // }
      let (ReadingOrder(mut unit), own, enemy, ap) = match unit_key {
        EitherOrBoth::Left(unit) => (unit, &mut goblins, &mut elves, goblin_ap),
        EitherOrBoth::Right(unit) => (unit, &mut elves, &mut goblins, elf_ap),
        EitherOrBoth::Both(..) => unreachable!(),
      };

      // if rounds_completed == INVESTIGATE_ROUND {
      //   println!("considering {unit:?}");
      // }

      if !own.contains_key(&ReadingOrder(unit)) {
        // if rounds_completed == INVESTIGATE_ROUND {
        //   println!("skipped");
        // }
        continue; // in case this unit was killed already
      }

      if enemy.is_empty() {
        break 'rounds;
      }

      let mut frontier: BinaryHeap<Sig> = enemy
        .keys()
        .map(|ReadingOrder(pos)| Sig {
          weight: 0,
          point: *pos,
          direction: None,
        })
        .collect();
      let mut seen: HashSet<Ix2> = HashSet::new();
      let mut arrows: Array<Option<Arrow>, Ix2> = Array::default(shape);
      let move_info: Option<(Arrow, Ix2)> = 'search: loop {
        let Some(Sig {
          weight,
          point,
          direction,
        }) = frontier.pop()
        else {
          break 'search None;
        };
        if !seen.insert(point) {
          continue 'search;
        }
        arrows[point] = direction;

        // println!(
        //   "peeping: {:?} from {:?}, weight {}",
        //   point, direction, weight
        // );

        for (dir, neighbour) in Arrow::READING_ORDER
          .iter()
          .copied()
          .map(|arr| (arr.reverse(), point + arr))
          .filter(|(_, n)| {
            n[0] < width
              && n[1] < height
              && !seen.contains(n)
              && empties.contains(n)
          })
        {
          if neighbour == unit {
            // nailed it
            break 'search Some((dir, point));
          } else if own.contains_key(&ReadingOrder(neighbour)) {
            continue;
          }

          frontier.push(Sig {
            weight: weight + 1,
            point: neighbour,
            direction: Some(dir),
          });
        }
      };

      //if rounds_completed == INVESTIGATE_ROUND {
      //  println!("{:?}", debug_arrowfield(&arrows));
      //}

      if let Some((arrow, target)) = move_info
        .filter(|(_, target)| !enemy.contains_key(&ReadingOrder(*target)))
      {
        // println!("Moving {:?} to: {:#?}", unit, arrow);
        let hp = own.remove(&ReadingOrder(unit)).unwrap();
        own.insert(ReadingOrder(target), hp);
        unit = target;
      }

      if let Some((target, _)) = Arrow::READING_ORDER
        .iter()
        .copied()
        .map(|arr| ReadingOrder(unit + arr))
        .filter_map(|target| Some((target, *enemy.get(&target)?)))
        .min_by_key(|(_, hp)| *hp)
      {
        if let Some(enemy_hp) = enemy.get_mut(&target) {
          if let Some(new_hp) =
            enemy_hp.checked_sub(ap).filter(|hp| *hp > 0)
          {
            *enemy_hp = new_hp;
          } else {
            enemy.remove(&target);
          }
        }
      }
    }

    rounds_completed += 1;

    // println!("After {} rounds completed:", rounds_completed);
    // println!("Elves: {:?}", elves);
    // println!("Goblins: {:?}", goblins);
    // println!(
    //   "{:?}",
    //   debug_map(&empties, &elves, &goblins, (width, height))
    // );
  }

  rounds_completed
}

fn main() {
  let lines: Vec<String> = stdin().lines().try_collect().unwrap();

  let (empties, goblins, elves, shape) = {
    let mut empties = HashSet::new();
    let mut goblins = FactionWarriors::new();
    let mut elves = FactionWarriors::new();

    let (width, height) = (lines[0].len(), lines.len());
    let shape = Shape::from(Ix2(width, height));

    for (y, line) in lines.iter().enumerate() {
      for (x, c) in line.chars().enumerate().filter(|(_, c)| *c != '#') {
        let point = Ix2(x, y);
        empties.insert(point);
        match c {
          '.' => {}
          'G' => {
            goblins.insert(ReadingOrder(point), STARTING_HP);
          }
          'E' => {
            elves.insert(ReadingOrder(point), STARTING_HP);
          }
          _ => panic!("invalid input"),
        }
      }
    }

    println!(
      "{:?}",
      debug_map(&empties, &elves, &goblins, (width, height))
    );

    (empties, goblins, elves, shape)
  };

  {
    let mut p1_goblins = goblins.clone();
    let mut p1_elves = elves.clone();
    let p1_rounds = run_game(&empties, &mut p1_goblins, &mut p1_elves, shape, 3, 3);
    println!("Rounds completed: {}", p1_rounds);

    let hp_remaining =
      p1_elves.values().sum::<u32>() + p1_goblins.values().sum::<u32>();

    println!("HP Remaining: {}", hp_remaining);
    println!("Part 1: {}", hp_remaining * p1_rounds);
  }

  let (mut lo_ap, mut hi_ap) = (4, 200);
  let mut last_outcome = 0;
  while lo_ap <= hi_ap {
    let cur_ap = (lo_ap + hi_ap) / 2;
    let mut cur_goblins = goblins.clone();
    let mut cur_elves = elves.clone();
    print!("trying {} - ", cur_ap);
    let rounds_taken = run_game(&empties, &mut cur_goblins, &mut cur_elves, shape, 3, cur_ap);
    let outcome = rounds_taken * cur_elves.values().sum::<u32>();
    if elves.len() > cur_elves.len() {
      println!("failed");
      // need to go up
      lo_ap = cur_ap + 1;
    } else {
      println!("succeeded");
      last_outcome = outcome;
      // need to go down
      hi_ap = cur_ap - 1;

    }
    //println!("{:?}", debug_map(&empties, &cur_elves, &cur_goblins, (shape.raw_dim()[0], shape.raw_dim()[1])));
  }

  println!("Part 2: {last_outcome}");
}
