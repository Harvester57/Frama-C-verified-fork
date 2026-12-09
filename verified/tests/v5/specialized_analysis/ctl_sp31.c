int wr_int(volatile int *p, int v) {
  (void)p;
  return v;
}
int main(void) {
  volatile int x;
  x = 42;
  x = 99;
  return 0;
}
