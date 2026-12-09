int x = 10;
void f(void) {
  int x = 20;
L:
  /*@ assert \at(x, Pre) == 10; */
  x = 30;
}
