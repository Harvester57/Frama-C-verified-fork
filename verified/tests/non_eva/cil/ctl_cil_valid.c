/* Control: safe constant folding, safe ternary, safe switch under -constfold -simplify-cfg. */
int sw(int x) {
  switch (x) {
  case 1: return 10;
  case 2: return 20;
  default: return 30;
  }
}

int main(void) {
  int a = (3 + 4) * 2;
  int b = sw(2);
  int c = (1 ? 5 : 6);
  /*@ assert a == 14 && b == 20 && c == 5; */
  return a + b + c;
}
