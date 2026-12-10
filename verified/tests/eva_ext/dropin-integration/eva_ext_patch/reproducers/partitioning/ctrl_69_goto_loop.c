volatile int nd;
int main(void) {
  int x = 0;
L:
  x++;
  if (nd) goto L;
  return x;
}
