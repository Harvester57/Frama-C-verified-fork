int g = 0;
void f(void) { /*@ assert g == 0; */ }
void caller(int c) {
  if (c) f();
}
