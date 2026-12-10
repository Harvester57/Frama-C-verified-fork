/*@ ghost static int gh(int x) { return x + 1; } */

int main(void) {
  int y = 42;
  /*@ ghost
    int r = 0;
  L:
    r = gh(y) + gh(y + 1);
  */
  return y;
}
