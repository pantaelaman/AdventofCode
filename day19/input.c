#include <stdio.h>

int main() {
  #ifdef EASY
  int target = 867;
  #else
  int target = 10551267;
  #endif

  int result = 0, b = 1;
  do {
    int a = 1;
    do {
      if (a*b == target)
        result += b;
      a++;
    } while (a <= target);
    b++;
  } while (b <= target);

  printf("Part 2: %d\n", result);
}
