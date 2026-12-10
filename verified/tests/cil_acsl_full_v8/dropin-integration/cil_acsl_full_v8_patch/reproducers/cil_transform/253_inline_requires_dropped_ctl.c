/* Control for #253: valid call dv(8, 2) satisfies callee requires d != 0. */
/*@ requires d != 0;
    ensures \result == n / d; */
int dv(int n, int d)
{
  return d ? n / d : 0;
}

int main(void)
{
  int r = dv(8, 2);
  /*@ assert r == 4; */
  return r;
}
