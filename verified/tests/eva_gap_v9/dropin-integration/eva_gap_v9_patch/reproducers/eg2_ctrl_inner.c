struct Empty {};
struct Inner { int x; struct Empty e; };

int main(void) {
  struct Inner in = { 2, {} };
  struct Empty e2 = in.e;
  (void)e2;
  /*@ assert in.x == 2; */
  return 0;
}
