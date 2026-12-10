struct S { int a; int b; };
void Frama_C_assert(struct S);
int main(void) {
  struct S s2 = { 0, 1 };
  Frama_C_assert(s2);
  return 0;
}
