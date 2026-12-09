int G;
void main(int c) {
  int x = c;
  /*@ impact_stmt; */
  x = !x;
  if (x) {
    G = 1;
  }
}
