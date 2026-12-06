use std::{collections::{HashSet, VecDeque}, io::stdin};

use itertools::Itertools;
use regex::Regex;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Button {
  Append(u32),
  Mult(u32),
  Div(u32),
  Exchange(u32, u32),
  Oct,
  Bksp,
}

impl Button {
  fn apply(&self, num: u32) -> u32 {
    let candidate = match self {
      Self::Append(d) => num * 10 + d,
      Self::Mult(n) => num * n,
      Self::Div(n) => num / n,
      Self::Exchange(from, to) => if num == 0 && *from == 0 {
        *to
      } else {
        itertools::iterate(num, |n| n / 10)
        .take_while(|n| *n > 0)
        .map(|n| n % 10)
        .scan(1, |st, d| {
          let out = *st * if d == *from { *to } else { d };
          *st *= 10;
          Some(out)
        })
        .sum::<u32>()
      },
      Self::Oct => itertools::iterate(num, |num| num / 8)
        .take_while(|n| *n > 0)
        .map(|n| n % 8)
        .scan(1, |st, d| {
          let out = *st * d;
          *st *= 10;
          Some(out)
        })
        .sum::<u32>(),
      Self::Bksp => num / 10,
    };

    if candidate > 9999 {
      num
    } else {
      candidate
    }
  }
}

impl core::fmt::Debug for Button {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Self::Append(d) => write!(f, "[{d}]"),
      Self::Mult(d) => write!(f, "[*{d}]"),
      Self::Div(d) => write!(f, "[/{d}]"),
      Self::Exchange(from, to) => write!(f, "[{from}->{to}]"),
      Self::Oct => write!(f, "[oct]"),
      Self::Bksp => write!(f, "[bksp]"),
    }
  }
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  // let contents = lines.join("\n");

  let button_regex = Regex::new(r"\[([^\]]+)\]").unwrap();
  let appension_regex = Regex::new(r"^(\d)$").unwrap();
  let mul_div_regex = Regex::new(r"^(\*|/)(\d)$").unwrap();
  let exchange_regex = Regex::new(r"^(\d)->(\d)$").unwrap();

  let buttons = button_regex
    .captures_iter(&lines[0])
    .map(|cap| {
      let inner = cap.get(1).unwrap().as_str();
      match inner {
        "oct" => Button::Oct,
        "bksp" => Button::Bksp,
        inner => {
          if appension_regex.is_match(inner) {
            Button::Append(inner.parse::<u32>().unwrap())
          } else if let Some((op, digit)) =
            mul_div_regex.captures(inner).and_then(|caps| {
              caps
                .iter()
                .skip(1)
                .map(|c| c.unwrap().as_str())
                .collect_tuple()
            })
          {
            let digit = digit.parse::<u32>().unwrap();
            match op {
              "*" => Button::Mult(digit),
              "/" => Button::Div(digit),
              _ => unimplemented!(),
            }
          } else if let Some((from, to)) =
            exchange_regex.captures(inner).and_then(|caps| {
              caps
                .iter()
                .skip(1)
                .map(|c| c.unwrap().as_str().parse::<u32>().unwrap())
                .collect_tuple()
            })
          {
            Button::Exchange(from, to)
          } else {
            unimplemented!()
          }
        }
      }
    })
    .collect_vec();

  let under3 = (1..=3)
    .flat_map(|n| itertools::repeat_n(buttons.iter(), n).multi_cartesian_product())
    //.inspect(|btns| print!("{btns:?} : "))
    .map(|comb| comb.iter().fold(0, |acc, btn| btn.apply(acc)))
    //.inspect(|res| println!("{res}"))
    .collect::<HashSet<_>>();

  let sum = under3.iter().sum::<u32>();
  println!("Part 1: {sum}");

  let mut all = HashSet::new();
  let mut frontier: Vec<u32> = vec![0];
  while let Some(n) = frontier.pop() {
    if !all.insert(n) {
      continue;
    }

    frontier.extend(buttons.iter().map(|btn| btn.apply(n)));
  }

  println!("Part 2: {}", all.iter().sum::<u32>());
}
