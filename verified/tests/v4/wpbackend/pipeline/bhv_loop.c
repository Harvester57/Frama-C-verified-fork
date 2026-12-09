/*@ behavior A: assumes n >= 0;
    behavior B: assumes n < 0; */
void g(int n) {
  int i = 0;
  /*@ for A, B: loop invariant inv: i <= n;
      loop assigns i; */
  while (i < n) i++;
}
