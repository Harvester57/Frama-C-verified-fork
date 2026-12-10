/* Issue #250: -ulevel 2 keeps loop invariant only on residual loop, so x >= 2
   (false at x == 0 entry) produces no alarm in Eva and is proved in WP. */
int main(void)
{
  int x = 0;
  /*@ loop invariant x >= 2;
      loop assigns x;
      loop variant 10 - x; */
  while (x < 10) x++;
  return x;
}
