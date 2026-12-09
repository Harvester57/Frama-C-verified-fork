int g = 0;
void f(void) { /*@ assert g == 0; */ }
void h(void) { }
void caller(int c) {
  void (*p)(void) = h;
  if (c) p = f;
  (*p)();
}
