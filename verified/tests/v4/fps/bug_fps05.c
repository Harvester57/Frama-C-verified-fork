int f1(int p1, int p2) { return p1; }
int f2(int q1, int q2) { return q2; }
int main(int c, int a, int b) {
  int (*fp)(int, int) = c ? f1 : f2;
  return fp(a, b);
}
