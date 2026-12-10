int *gp;
int main(void) {
  int i = 0;
  /*@ loop widen_hints *gp, 10; */
  while (i < 100) { i++; }
  return i;
}
