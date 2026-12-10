struct Empty {};
struct Inner { int x; struct Empty e; };
struct Outer { int a; struct Inner inner; };

int main(void) {
  struct Outer o = { 1, { 2, {} } };
  struct Empty e2 = o.inner.e;
  (void)e2;
  /*@ assert o.a == 1; */
  return 0;
}
