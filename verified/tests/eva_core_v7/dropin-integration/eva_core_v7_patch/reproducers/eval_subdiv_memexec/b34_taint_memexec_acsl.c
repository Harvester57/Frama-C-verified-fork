volatile int v;
int g, h, x;

void f(void) {
  /*@ taint g; */
  x = 1;
}

int main(void) {
  h = v;
  /*@ taint h; */
  g = v;
  f();
  Frama_C_domain_show_each_1(g);
  g = 0;
  g = v;
  f();
  Frama_C_domain_show_each_2(g);
  return 0;
}
