typedef int T;
int apply(int (T), int (T));
int apply(int (*a)(int), int (*b)(int)) {
  return a(1) + b(2);
}
static int inc(int x) { return x + 1; }
int main(void) {
  return apply(inc, inc);
}
