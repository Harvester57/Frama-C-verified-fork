int G;
void callee(int v) {
  int x = v;
  int y = x + 1;
}
void main(void) {
  /*@ impact_stmt; */
  G = 1;
  callee(G);
}
