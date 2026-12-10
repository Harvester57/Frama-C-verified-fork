volatile int nondet;
struct S { int a; int b; };
int main(void) {
  struct S s;
  int reached = 0;
  s.a = 1;
  if (nondet) s.b = 2;
  /*@ assert a: !\initialized(&s); */
  reached = 1;
  return reached;
}
