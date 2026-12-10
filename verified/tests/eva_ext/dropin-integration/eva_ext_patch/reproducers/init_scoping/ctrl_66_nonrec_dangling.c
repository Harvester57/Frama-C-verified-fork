int main(void) {
  int *p = 0;
  { int x = 42; p = &x; }
  /*@ assert \dangling(&p); */
  return 0;
}
