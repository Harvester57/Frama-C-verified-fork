/* Issue #243: cabs2cil forwards ASet target into ?: branches, skipping conversion
 * to tresult (unsigned int). Concretely f(1) == 4294967295LL. */
static long long f(int c) {
  long long x;
  x = c ? -1 : 0u;
  return x;
}

int main(void) {
  long long r = f(1);
  /*@ assert r == 4294967295LL; */
  return (int)(r == 4294967295LL);
}
