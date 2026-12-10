volatile int nd;
int main(void) {
  int x = 0;
L:
  //@ merge x;
  x++;
  if (nd) goto L;
  return x;
}
