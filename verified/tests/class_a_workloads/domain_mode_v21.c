volatile int nondet_dm;

/*@
  assigns \nothing;
  behavior b1:
    assumes x >= 0;
    ensures a >= 1 && a <= 10;
  behavior b2:
    assumes x < 0;
    ensures a >= 2 && a <= 12;
  behavior b3:
    assumes y >= 0;
    ensures b >= 3 && b <= 11;
  behavior b4:
    assumes y < 0;
    ensures b >= 4 && b <= 14;
  complete behaviors b1, b2;
  complete behaviors b3, b4;
*/
extern int clamp2(int x, int y, int a, int b);

int f(int a, int b) {
  int x = nondet_dm;
  int y = nondet_dm;
  int c = clamp2(x, y, a, b);
  return c + (a - b);
}

int main(void) {
  int a = nondet_dm ? 5 : 6;
  int b = nondet_dm ? 7 : 8;
  return f(a, b);
}
