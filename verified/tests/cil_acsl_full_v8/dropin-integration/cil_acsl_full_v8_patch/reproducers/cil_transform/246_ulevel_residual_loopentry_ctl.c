/* Control for #246: valid loop assertion without LoopEntry mismatch is proved under -ulevel 2 -wp. */
int main(void)
{
  int x = 0;
  /*@ loop invariant 0 <= x <= 10;
      loop assigns x;
      loop variant 10 - x; */
  while (x < 10) {
    if (x >= 2) {
      /*@ assert x >= 2; */
    }
    x++;
  }
  return x;
}
