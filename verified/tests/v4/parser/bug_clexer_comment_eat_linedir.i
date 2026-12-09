int main(void) {
  int x = 0;
# 1 "foo\\"
  x = 1;
  /* " */
  /*@ assert swallowed_x: x == 0; */
  return x;
}
