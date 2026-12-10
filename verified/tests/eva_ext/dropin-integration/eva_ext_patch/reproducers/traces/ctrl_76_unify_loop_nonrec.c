/*@ assigns \result \from n; */
int rec(int n) {
  int s = 0;
  for (int i = 0; i < n; i++) {
    if (i == 2) s += rec(n - 1);
    else s += i;
  }
  return s;
}
void main(void) { int r = rec(4); (void)r; }
