struct S { int a; int b; } s;
int leaf(void) {
  int v = 0;
  /*@ impact_stmt; */
  v = 1;
  return v;
}
void g1(void) { s.a = leaf(); s.b = 0; }
void g2(void) { s.b = leaf(); s.a = 0; }
int main(int c) {
  void (*fp)(void) = c ? &g1 : &g2;
  fp();
  int ua = s.a;
  int ub = s.b;
  return ua + ub;
}
