use std::collections::HashSet;

fn main() {
  println!("Part 1: {}", halt());
  println!("Part 2: {}", halt_last());
}

fn halt() -> i64 {
  let mut acc = 0;
  let mut bound = acc | 0x10000;
  acc = 0x10c597;

  while bound > 0 {
    acc = (((acc + (bound & 0xff)) & 0xffffff) * 0x1016b) & 0xffffff;
    //println!("{i} = {acc:06x}");

    bound >>= 8;
  }

  acc
}

fn halt_last() -> i64 {
  let mut cache = HashSet::new();

  core::iter::successors(Some(0), |old_acc| {
    let mut acc = *old_acc;
    let mut bound = acc | 0x10000;
    acc = 0x10c597;

    while bound > 0 {
      acc = (((acc + (bound & 0xff)) & 0xffffff) * 0x1016b) & 0xffffff;
      bound >>= 8;
    }

    cache.insert(acc).then_some(acc)
  })
  .last()
  .unwrap()
}
