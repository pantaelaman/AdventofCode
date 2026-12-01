#![feature(stmt_expr_attributes)]
#![feature(try_blocks)]
use std::io::stdin;

use bitflags::bitflags;
use itertools::Itertools;
use regex::Regex;

bitflags! {
  #[derive(Clone, Copy, PartialEq, Eq, Debug)]
  pub struct OpcodePoss: u16 {
    const ADDR = 0x0001;
    const ADDI = 0x0002;
    const MULR = 0x0004;
    const MULI = 0x0008;
    const BANR = 0x0010;
    const BANI = 0x0020;
    const BORR = 0x0040;
    const BORI = 0x0080;
    const SETR = 0x0100;
    const SETI = 0x0200;
    const GTIR = 0x0400;
    const GTRI = 0x0800;
    const GTRR = 0x1000;
    const EQIR = 0x2000;
    const EQRI = 0x4000;
    const EQRR = 0x8000;
  }
}

const POSSIBLE_OPCODES: [Opcode; 16] = [
  Opcode::Addr,
  Opcode::Addi,
  Opcode::Mulr,
  Opcode::Muli,
  Opcode::Banr,
  Opcode::Bani,
  Opcode::Borr,
  Opcode::Bori,
  Opcode::Setr,
  Opcode::Seti,
  Opcode::Gtir,
  Opcode::Gtri,
  Opcode::Gtrr,
  Opcode::Eqir,
  Opcode::Eqri,
  Opcode::Eqrr,
];

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u16)]
enum Opcode {
  Addr = 0x0001,
  Addi = 0x0002,
  Mulr = 0x0004,
  Muli = 0x0008,
  Banr = 0x0010,
  Bani = 0x0020,
  Borr = 0x0040,
  Bori = 0x0080,
  Setr = 0x0100,
  Seti = 0x0200,
  Gtir = 0x0400,
  Gtri = 0x0800,
  Gtrr = 0x1000,
  Eqir = 0x2000,
  Eqri = 0x4000,
  Eqrr = 0x8000,
}

#[derive(Debug)]
enum OpcodePossError {
  NonDeterministic(u16),
  Impossible,
}

impl TryFrom<OpcodePoss> for Opcode {
  type Error = OpcodePossError;

  fn try_from(value: OpcodePoss) -> Result<Self, Self::Error> {
    Ok(match value.bits() {
      0 => return Err(OpcodePossError::Impossible),
      0x0001 => Self::Addr,
      0x0002 => Self::Addi,
      0x0004 => Self::Mulr,
      0x0008 => Self::Muli,
      0x0010 => Self::Banr,
      0x0020 => Self::Bani,
      0x0040 => Self::Borr,
      0x0080 => Self::Bori,
      0x0100 => Self::Setr,
      0x0200 => Self::Seti,
      0x0400 => Self::Gtir,
      0x0800 => Self::Gtri,
      0x1000 => Self::Gtrr,
      0x2000 => Self::Eqir,
      0x4000 => Self::Eqri,
      0x8000 => Self::Eqrr,
      bits => return Err(OpcodePossError::NonDeterministic(bits)),
    })
  }
}

struct Instr {
  opcode: Opcode,
  a: usize,
  b: usize,
  c: usize,
}

impl Instr {
  fn apply(&self, regs: &mut [usize; 4]) -> bool {
    let res: Option<()> = try {
      #[rustfmt::skip]
      match self.opcode {
        Opcode::Addr => *regs.get_mut(self.c)? = *regs.get(self.a)? + *regs.get(self.b)?,
        Opcode::Addi => *regs.get_mut(self.c)? = *regs.get(self.a)? + self.b,
        Opcode::Mulr => *regs.get_mut(self.c)? = *regs.get(self.a)? * *regs.get(self.b)?,
        Opcode::Muli => *regs.get_mut(self.c)? = *regs.get(self.a)? * self.b,
        Opcode::Banr => *regs.get_mut(self.c)? = *regs.get(self.a)? & *regs.get(self.b)?,
        Opcode::Bani => *regs.get_mut(self.c)? = *regs.get(self.a)? & self.b,
        Opcode::Borr => *regs.get_mut(self.c)? = *regs.get(self.a)? | *regs.get(self.b)?,
        Opcode::Bori => *regs.get_mut(self.c)? = *regs.get(self.a)? | self.b,
        Opcode::Setr => *regs.get_mut(self.c)? = *regs.get(self.a)?,
        Opcode::Seti => *regs.get_mut(self.c)? = self.a,
        Opcode::Gtir => *regs.get_mut(self.c)? = (self.a > *regs.get(self.b)?) as usize,
        Opcode::Gtri => *regs.get_mut(self.c)? = (*regs.get(self.a)? > self.b) as usize,
        Opcode::Gtrr => *regs.get_mut(self.c)? = (regs.get(self.a)? > regs.get(self.b)?) as usize,
        Opcode::Eqir => *regs.get_mut(self.c)? = (self.a == *regs.get(self.b)?)  as usize,
        Opcode::Eqri => *regs.get_mut(self.c)? = (*regs.get(self.a)? == self.b) as usize,
        Opcode::Eqrr => *regs.get_mut(self.c)? = (regs.get(self.a)? == regs.get(self.b)?) as usize,
      }
    };
    res.is_some()
  }
}

#[derive(Debug)]
struct Test {
  before: [usize; 4],
  after: [usize; 4],
  unk_opcode: usize,
  a: usize,
  b: usize,
  c: usize,
}

impl Test {
  fn trial(&self) -> OpcodePoss {
    let mut posses = OpcodePoss::empty();
    for poss_opcode in POSSIBLE_OPCODES {
      let mut test_regs = self.before;
      let test_instr = Instr {
        opcode: poss_opcode,
        a: self.a,
        b: self.b,
        c: self.c,
      };
      if test_instr.apply(&mut test_regs) && test_regs == self.after {
        posses |= OpcodePoss::from_bits_retain(poss_opcode as u16);
      }
    }
    posses
  }
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();

  let quadnum_regex = Regex::new(r"\d+").unwrap();
  let parse_nums = move |line| {
    quadnum_regex
      .find_iter(line)
      .map(|num| num.as_str().parse::<usize>().unwrap())
      .collect_array::<4>()
      .unwrap()
  };

  let mut lines_iter = lines.iter();
  let mut tests: Vec<Test> = Vec::new();
  loop {
    let test_line = lines_iter.next().unwrap();
    if test_line.is_empty() {
      lines_iter.next();
      break;
    }

    let before = test_line;
    let (test_instr, after) =
      (&mut lines_iter).take(2).collect_tuple().unwrap();
    let before_regs = parse_nums(before);
    let after_regs = parse_nums(after);
    let [opcode, a, b, c] = parse_nums(test_instr);
    tests.push(Test {
      before: before_regs,
      after: after_regs,
      unk_opcode: opcode,
      a,
      b,
      c,
    });

    lines_iter.next();
  }

  let mut n_complex_tests = 0;
  let mut possibilities: [OpcodePoss; 16] =
    tests.iter().fold([OpcodePoss::all(); 16], |mut acc, test| {
      let trial_result = test.trial();
      if trial_result.bits().count_ones() >= 3 {
        n_complex_tests += 1;
      }
      acc[test.unk_opcode] &= trial_result;
      acc
    });

  println!("Part 1: {}", n_complex_tests);

  //println!("Poss: {:#?}", possibilities);

  let opcode_map: [Opcode; 16] = {
    let mut opcode_map: [Option<Opcode>; 16] = Default::default();
    'trial: while opcode_map.iter().any(Option::is_none) {
      for (opcode, posses) in possibilities.iter().enumerate() {
        let posses = *posses;
        if opcode_map[opcode].is_none()
          && let Ok(determined) = Opcode::try_from(posses)
        {
          opcode_map[opcode] = Some(determined);
          for posses_mod in possibilities.iter_mut() {
            posses_mod.remove(posses);
          }
          continue 'trial;
        }
      }
    }
    core::array::from_fn(|i| opcode_map[i].unwrap())
  };
  println!("Opcodes: {:?}", opcode_map);

  let instrs = lines_iter
    .map(|line| {
      let [opcode, a, b, c] = parse_nums(line);
      Instr {
        opcode: opcode_map[opcode],
        a,
        b,
        c,
      }
    })
    .collect_vec();

  let mut regs = [0; 4];
  for instr in instrs {
    let res = instr.apply(&mut regs);
    debug_assert!(res);
  }
  println!("Part 2: {}", regs[0]);
}
