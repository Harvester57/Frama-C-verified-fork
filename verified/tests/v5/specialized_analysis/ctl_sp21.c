struct S { int a; int b; };
struct S s;
int main(void) {
  int *q = &s.b;
  return *q;
}
