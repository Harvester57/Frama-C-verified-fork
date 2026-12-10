struct S { int x; int y; };

int main(void) {
  struct S s = {0, 0};
  int *p = &s.x;
  int a = (s.x = 1);
  int b = (*p = 2);
  /*@ assert ctl_seq: a + b == 3; */
  return (a + b == 3) ? 0 : 1;
}
