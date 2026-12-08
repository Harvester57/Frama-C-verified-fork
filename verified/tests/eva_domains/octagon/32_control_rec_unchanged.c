/* Control for issue #32: recursive call that does not modify caller's x or y.

   Concretely: rec(0) only modifies global g, so caller's y - x == 1 still
   holds after rec(n - 1) returns.

   cvalue alone cannot relate x and y (x in {1, 2}, y in {2, 3}, d in [0..2]);
   both native octagon and verified-octagon prove d == 1 Valid. */
volatile int v;
int g = 0;

void rec(int n) {
  if (n <= 0) {
    g = v ? 10 : 20;
    return;
  }
  int x = v ? 1 : 2;
  int y = x + 1;
  rec(n - 1);
  int d = y - x;
  /*@ check d == 1; */
}

int main(void) {
  rec(1);
  return g;
}
