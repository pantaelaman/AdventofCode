#![feature(stmt_expr_attributes)]
#![feature(try_blocks)]
use std::{fmt::Debug, io::stdin};

use itertools::Itertools;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Opcode {
  Addr,
  Addi,
  Mulr,
  Muli,
  Banr,
  Bani,
  Borr,
  Bori,
  Setr,
  Seti,
  Gtir,
  Gtri,
  Gtrr,
  Eqir,
  Eqri,
  Eqrr,
}

struct Instr {
  opcode: Opcode,
  a: usize,
  b: usize,
  c: usize,
}

impl Debug for Instr {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self.opcode {
      Opcode::Addr => write!(f, "{} <- [{}] + [{}]", self.c, self.a, self.b),
      Opcode::Addi => write!(f, "{} <- [{}] +  {}", self.c, self.a, self.b),
      Opcode::Mulr => write!(f, "{} <- [{}] * [{}]", self.c, self.a, self.b),
      Opcode::Muli => write!(f, "{} <- [{}] *  {}", self.c, self.a, self.b),
      Opcode::Banr => write!(f, "{} <- [{}] & [{}]", self.c, self.a, self.b),
      Opcode::Bani => write!(f, "{} <- [{}] &  {}", self.c, self.a, self.b),
      Opcode::Borr => write!(f, "{} <- [{}] | [{}]", self.c, self.a, self.b),
      Opcode::Bori => write!(f, "{} <- [{}] |  {}", self.c, self.a, self.b),
      Opcode::Setr => write!(f, "{} <- [{}]", self.c, self.a),
      Opcode::Seti => write!(f, "{} <-  {}", self.c, self.a),
      Opcode::Gtir => write!(f, "{} <-  {}  > [{}]", self.c, self.a, self.b),
      Opcode::Gtri => write!(f, "{} <- [{}] >  {}", self.c, self.a, self.b),
      Opcode::Gtrr => write!(f, "{} <- [{}] > [{}]", self.c, self.a, self.b),
      Opcode::Eqir => write!(f, "{} <-  {}  = [{}]", self.c, self.a, self.b),
      Opcode::Eqri => write!(f, "{} <- [{}] =  {}", self.c, self.a, self.b),
      Opcode::Eqrr => write!(f, "{} <- [{}] = [{}]", self.c, self.a, self.b),
    }
  }
}

impl Instr {
  fn apply(&self, regs: &mut [i32; 6]) -> bool {
    let res: Option<()> = try {
      #[rustfmt::skip]
      match self.opcode {
        Opcode::Addr => *regs.get_mut(self.c)? = *regs.get(self.a)? + *regs.get(self.b)?,
        Opcode::Addi => *regs.get_mut(self.c)? = *regs.get(self.a)? + self.b as i32,
        Opcode::Mulr => *regs.get_mut(self.c)? = *regs.get(self.a)? * *regs.get(self.b)?,
        Opcode::Muli => *regs.get_mut(self.c)? = *regs.get(self.a)? * self.b as i32,
        Opcode::Banr => *regs.get_mut(self.c)? = *regs.get(self.a)? & *regs.get(self.b)?,
        Opcode::Bani => *regs.get_mut(self.c)? = *regs.get(self.a)? & self.b as i32,
        Opcode::Borr => *regs.get_mut(self.c)? = *regs.get(self.a)? | *regs.get(self.b)?,
        Opcode::Bori => *regs.get_mut(self.c)? = *regs.get(self.a)? | self.b as i32,
        Opcode::Setr => *regs.get_mut(self.c)? = *regs.get(self.a)?,
        Opcode::Seti => *regs.get_mut(self.c)? = self.a as i32,
        Opcode::Gtir => *regs.get_mut(self.c)? = (self.a as i32 > *regs.get(self.b)?) as i32,
        Opcode::Gtri => *regs.get_mut(self.c)? = (*regs.get(self.a)? > self.b as i32) as i32,
        Opcode::Gtrr => *regs.get_mut(self.c)? = (regs.get(self.a)? > regs.get(self.b)?) as i32,
        Opcode::Eqir => *regs.get_mut(self.c)? = (self.a as i32 == *regs.get(self.b)?) as i32,
        Opcode::Eqri => *regs.get_mut(self.c)? = (*regs.get(self.a)? == self.b as i32) as i32,
        Opcode::Eqrr => *regs.get_mut(self.c)? = (regs.get(self.a)? == regs.get(self.b)?) as i32,
      }
    };
    res.is_some()
  }
}

fn main() {
  let lines = stdin().lines().map(|line| line.unwrap()).collect_vec();
  // let contents = lines.join("\n");
  let rip = lines[0]
    .split_whitespace()
    .last()
    .unwrap()
    .parse::<usize>()
    .unwrap();
  let instrs = lines[1..]
    .iter()
    .map(|line| {
      let mut ws = line.split_whitespace();
      let opcode = match ws.next().unwrap() {
        "addr" => Opcode::Addr,
        "addi" => Opcode::Addi,
        "mulr" => Opcode::Mulr,
        "muli" => Opcode::Muli,
        "banr" => Opcode::Banr,
        "bani" => Opcode::Bani,
        "borr" => Opcode::Borr,
        "bori" => Opcode::Bori,
        "setr" => Opcode::Setr,
        "seti" => Opcode::Seti,
        "gtir" => Opcode::Gtir,
        "gtri" => Opcode::Gtri,
        "gtrr" => Opcode::Gtrr,
        "eqir" => Opcode::Eqir,
        "eqri" => Opcode::Eqri,
        "eqrr" => Opcode::Eqrr,
        _ => unimplemented!(),
      };

      let (a, b, c) = ws
        .map(|w| w.parse::<usize>().unwrap())
        .collect_tuple()
        .unwrap();

      Instr { opcode, a, b, c }
    })
    .collect_vec();

  let p1_regs = exec_prog(&instrs, [0; 6], rip);
  //println!("Part 1: {}", p1);
  let p2_regs = exec_prog(&instrs, [1, 0, 0, 0, 0, 0], rip);

  print!("{:?}", analyze_prog(&instrs, rip));

  const TARGET_REG: usize = 1;
  println!("Part 1: {}", factors(p1_regs[TARGET_REG]).sum::<i32>());
  println!("Part 2: {}", factors(p2_regs[TARGET_REG]).sum::<i32>());
}

fn exec_prog(instrs: &[Instr], mut regs: [i32; 6], rip: usize) -> [i32; 6] {
  let mut ip: usize = 0;

  while let Some(instr) = instrs.get(ip) {
    if ip == 1 {
      println!("Regs @ start: {:?}", regs);
      break;
    }

    regs[rip] = ip as i32;
    instr.apply(&mut regs);
    ip = regs[rip] as usize + 1;
  }

  regs
}

fn analyze_prog(instrs: &[Instr], rip: usize) -> impl Debug {
  core::fmt::from_fn(move |f| {
    for (line, instr) in instrs.iter().enumerate() {
      write!(f, "{:02}| ", line)?;
      if instr.c == rip {
        match instr.opcode {
          Opcode::Addr if instr.b == rip => writeln!(f, "JMP (+a) [{}] + 1", instr.a)?,
          Opcode::Addr if instr.a == rip => writeln!(f, "JMP (+b) [{}] + 1", instr.b)?,
          Opcode::Addi if instr.a == rip => writeln!(f, "GOTO #{}", line + instr.b + 1)?,
          Opcode::Setr => writeln!(f, "GOTO [{}] + 1", instr.a)?,
          Opcode::Seti => writeln!(f, "GOTO #{}", instr.a + 1)?,
          _ => writeln!(f, "?? {instr:?}")?,
        }
      } else {
        writeln!(f, "{instr:?}")?;
      }
    }
    Ok(())
  })
}

fn factors(num: i32) -> impl Iterator<Item = i32> {
  (1..=num).filter(move |i| num % i == 0)
}
