int g = 5;
__attribute__((constructor)) static void ctor(void) { g = 9; }
int main(void) {
  //@ check M_ctor: g == 5;
  return g;
}
