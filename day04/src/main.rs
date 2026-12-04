use std::io::stdin;

use itertools::Itertools;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Color {
  Red,
  Orange,
  Yellow,
  Green,
  Blue,
  Violet,
}

fn parse_barcode(line: &str) -> Vec<Option<Color>> {
  line
    .chars()
    .map(|c| match c {
      'r' => Some(Color::Red),
      'o' => Some(Color::Orange),
      'y' => Some(Color::Yellow),
      'g' => Some(Color::Green),
      'b' => Some(Color::Blue),
      'v' => Some(Color::Violet),
      '?' => None,
      _ => unimplemented!(),
    })
    .collect_vec()
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let barcodes = lines.iter().map(|line| parse_barcode(line)).collect_vec();

  let n_instrs_total =
    barcodes.iter().map(|bc| solve_barcode(bc)).sum::<usize>();
  println!("Part 1: {n_instrs_total}");

  let megabarcode = parse_barcode(&lines.concat());
  let n_instrs_mega = solve_barcode(&megabarcode);
  println!("Part 2: {n_instrs_mega}");
}

fn solve_barcode(barcode: &[Option<Color>]) -> usize {
  (1..=barcode.len())
    .take_while_inclusive(|n_instrs| {
      let mut instrs: Vec<Option<Color>> =
        barcode[0..*n_instrs].iter().copied().collect_vec();

      for match_start in (*n_instrs..barcode.len()).step_by(*n_instrs) {
        for (mut instr, trial) in instrs.iter_mut().zip(
          barcode[match_start..(match_start + n_instrs).min(barcode.len())]
            .iter(),
        ) {
          match (&mut instr, trial) {
            (Some(ic), Some(tc)) if ic != tc => return true,
            (None, Some(tc)) => *instr = Some(*tc),
            _ => {}
          }
        }
      }

      false
    })
    .last()
    .unwrap()
}
