/* Issue #246: -ulevel 2 leaves \at(x, LoopEntry) unchanged in residual loop,
   allowing WP to prove the false assertion \at(x, LoopEntry) == 2. */
int main(void)
{
  int x = 0;
  /*@ loop invariant 0 <= x <= 10;
      loop assigns x;
      loop variant 10 - x; */
  while (x < 10) {
    if (x >= 2) {
      /*@ assert \at(x, LoopEntry) == 2; */
    }
    x++;
  }
  return x;
}
