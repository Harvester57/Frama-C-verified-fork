void main(void) {
  int requires = 100;
  int x = 1;
  /*@ check (requires - x < 0); */
  x = 1;
}
