unsigned int x = 0;
int y = 0;
int f(int cond, int a, int b) {
  if (cond) {
    while (1) {
      while (1) {
        if (b <= 0) break;
        b--;
        x++;
      }
      if (a <= 0) break;
      a--;
    }
  } else {
    y = 1;
  }
  return y;
}
