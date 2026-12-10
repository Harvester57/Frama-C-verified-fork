int g = 0;

int main(void) {
  g = 42;
  /*@ assert ctl_direct_g: g == 42; */
  return (g == 42) ? 0 : 1;
}
