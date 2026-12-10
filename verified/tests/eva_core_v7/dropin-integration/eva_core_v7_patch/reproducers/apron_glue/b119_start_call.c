static unsigned int g_out = 0u;
static void callee(unsigned int p) {
  /*@ assert p == 0u || p == 4294967295u; */
  g_out = p;
}
int main(void) {
  unsigned int a = 4294967295u;
  callee(a + 1u);
  unsigned int r1 = g_out;
  unsigned int u = 1u;
  callee(-u);
  unsigned int r2 = g_out;
  /*@ assert r1 == 0u; */
  /*@ assert r2 == 4294967295u; */
  return (int)(r1 + r2);
}
