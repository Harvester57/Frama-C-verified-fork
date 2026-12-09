int g = 5;
static void ctor(void) { g = 9; }
int main(void) {
  ctor();
  //@ check M_ctor: g == 5;
  return g;
}
