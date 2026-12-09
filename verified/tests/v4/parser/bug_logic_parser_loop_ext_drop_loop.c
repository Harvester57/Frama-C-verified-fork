/*@ behavior b1: assumes n >= 0; */
void f(int n, int *g) {
  int i = 0;
  /*@
    for b1:
      loop invariant 0 <= i <= n;
      loop assigns \nothing;
      loop allocates \nothing;
    for b1:
      loop allocates \nothing;
    loop variant n - i;
  */
  while (i < n) { i++; *g = i; }
}
