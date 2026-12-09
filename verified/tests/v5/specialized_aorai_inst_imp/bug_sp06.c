void g(void) {}
void h(void) {}
int main(int n, int m) {
  g();
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < m; j++) {
      h();
      return 0;
    }
  }
  return 0;
}
