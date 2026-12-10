struct S { int a; int b; };
void Frama_C_assert(struct S);
int main(void) {
  struct S s1;
  Frama_C_assert(s1);
  return 0;
}
