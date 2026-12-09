struct S { int a; int b; } s;
int leaf(void) {
  int v = 0;
  /*@ impact_stmt; */
  v = 1;
  return v;
}
void g1(void) { s.a = leaf(); }
int main(void) {
  g1();
  int ua = s.a;
  return ua;
}
