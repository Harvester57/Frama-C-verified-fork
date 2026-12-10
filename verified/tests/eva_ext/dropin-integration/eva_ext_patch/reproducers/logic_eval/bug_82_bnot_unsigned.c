volatile unsigned nd;
int reached;
int main(void) {
  unsigned u = nd;
  /*@ assert neg: ~(u + 0) < 0; */
  reached = 1;
  return reached;
}
