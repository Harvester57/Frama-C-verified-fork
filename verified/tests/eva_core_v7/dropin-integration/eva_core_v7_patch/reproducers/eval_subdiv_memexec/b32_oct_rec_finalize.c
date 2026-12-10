volatile int v;
int reached = 0;

void rec(int n, int *p) {
  if (p != (int *)0) {
    *p = v ? 10 : 20;
    return;
  }
  int a = v ? 1 : 2;
  int x = a;
  int y = x + 1;
  if (n > 0) {
    rec(n - 1, &x);
    int d = x - y;
    (void)d;
    if (x == 10) {
      reached = 1;
    }
  }
}

int main(void) {
  rec(1, (int *)0);
  Frama_C_show_each_reached(reached);
  return 0;
}
