int G;
int f(int a, int *p) { *p = a; return a + 1; }
int main(void) {
  int r = f(4, &G);
  /*@ assert reach: \true; */
  return r + G;
}
