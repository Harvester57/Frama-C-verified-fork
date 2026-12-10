void f(void) {
  if ((unsigned long)&f > 100UL) { int a = 1; (void)a; } else { int b = 2; (void)b; }
}
void main(void) { f(); }
