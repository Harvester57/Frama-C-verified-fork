void g(int a, int b) { (void)a; (void)b; }
int main(void) {
  void (*fp)() = (void (*)())&g;
  fp(1);
  return 0;
}
