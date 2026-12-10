/* Control for #250: valid loop invariant 0 <= x <= 10 holds on all copies and residual loop. */
int main(void)
{
  int x = 0;
  /*@ loop invariant 0 <= x <= 10;
      loop assigns x;
      loop variant 10 - x; */
  while (x < 10) x++;
  return x;
}
