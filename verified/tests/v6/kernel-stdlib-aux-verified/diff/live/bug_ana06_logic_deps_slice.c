int g = 0;

/*@ logic integer read_g{L} = \at(g, L); */

int main(void) {
  g = 42;
  /*@ assert bug_tapp_g: read_g == 42; */
  return (g == 42) ? 0 : 1;
}
