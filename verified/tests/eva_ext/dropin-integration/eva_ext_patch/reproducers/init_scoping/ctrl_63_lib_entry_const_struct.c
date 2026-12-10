struct S { const int a; int b; };
struct S s = { 42, 7 };
int main(void) {
  int r = s.a;
  /*@ assert r == 42; */
  return r;
}
