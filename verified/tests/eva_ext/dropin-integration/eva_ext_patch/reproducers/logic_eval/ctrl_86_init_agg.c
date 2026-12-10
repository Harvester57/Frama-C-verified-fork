struct S { int a; int b; };
int main(void) {
  struct S s = {1, 2};
  /*@ check c: \initialized(&s); */
  return s.a;
}
