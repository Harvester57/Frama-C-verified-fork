int g;
volatile int c;
void nonterm(void) {
  int x = g;
  (void)x;
  while (1) {}
}
void main(void) {
  if (c) g = 1;
  nonterm();
}
