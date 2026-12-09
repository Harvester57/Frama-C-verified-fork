struct S { int a; int b; };
struct S s;
int main(void) {
  struct S *p = &s;
  return p->b;
}
