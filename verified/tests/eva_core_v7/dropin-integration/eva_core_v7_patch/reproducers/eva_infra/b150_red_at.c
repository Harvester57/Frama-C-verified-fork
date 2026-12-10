int main(void) {
  int x = 1;
  L: x = 2;
  /*@ assert \at(x, L) == 99; */
  return x;
}
