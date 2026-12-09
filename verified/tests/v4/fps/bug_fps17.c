int G;
void callee(void) {
  int x = G;
  int y = x + 1;
}
void main(void) {
  /*@ impact_stmt; */
  G = 1;
  callee();
}
