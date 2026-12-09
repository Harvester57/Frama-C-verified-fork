void g(void) {}
void h(void) {}
int main(int n) {
  g();
  for (int i = 0; i < n; i++) {
    h();
    return 0;
  }
  return 0;
}
