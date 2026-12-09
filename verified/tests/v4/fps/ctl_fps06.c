int x = 0, y = 0;
int f(int cond, int a) {
  if (cond) {
    do { x++; a--; } while (a > 0);
  } else {
    y = 1;
  }
  return y;
}
