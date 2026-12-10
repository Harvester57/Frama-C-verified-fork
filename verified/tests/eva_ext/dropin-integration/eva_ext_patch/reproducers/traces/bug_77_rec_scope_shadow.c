int fact(int n) {
  if (n <= 1) return 1;
  return n * fact(n - 1);
}
int g_res;
void main(void) { g_res = fact(5); }
