int G;
void callee(void) {
  G = 1;
}
void main(int c) {
  int x = c;
  /*@ impact_stmt; */
  x = !x;
  if (x) {
    callee();
  }
}
