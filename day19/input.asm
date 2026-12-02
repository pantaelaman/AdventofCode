// [sw, acc, a, b, cond, ?, ?]

  goto start;

prog:
  b = 1
reset_a:
  a = 1
easy_loop:
  cond = a * b
  cond = cond == acc
  if (cond)
    sw += b

  a += 1
  cond = a > acc
  if (!cond) goto easy_loop;

  b += 1
  cond = b > acc
  if (!cond) goto reset_a;

  halt;

start:
  acc += 2;
  acc *= acc;
  acc *= 19;

  cond += 1;
  cond *= 22;
  cond += 9;

  acc += cond;

  if (!sw) goto prog;

  // hard setup
  cond = 27;
  cond *= 28;
  cond += 29;
  cond *= 30;
  cond *= 14;
  cond *= 32;
  acc += cond;
  sw = 0;
  
  goto prog;
