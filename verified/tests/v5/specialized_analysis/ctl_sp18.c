int g;
volatile int c;
void term(void) {
  int x = g;
  (void)x;
}
void main(void) {
  if (c) g = 1;
  term();
}
