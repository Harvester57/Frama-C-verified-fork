/* Issue #253: -inline-calls turns callee requires into unchecked statement contract,
   reporting dv(7, 0) (violating d != 0) as 100% proven in Eva and WP. */
/*@ requires d != 0;
    ensures \result == n / d; */
int dv(int n, int d)
{
  return d ? n / d : 0;
}

int main(void)
{
  int r = dv(7, 0);
  /*@ assert r == 0; */
  return r;
}
