int g;
int f(void) {
  /*@ assert g == 42; */
  return 1;
}
int main(void) {
  g = 42;
  int r = f();
  return r;
}
