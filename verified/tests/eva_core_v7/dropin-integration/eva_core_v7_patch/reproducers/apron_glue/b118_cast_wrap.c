int main(void) {
  unsigned int a = 4294967295u;
  unsigned long long y = (unsigned long long)(a + 1u);
  unsigned int u = 1u;
  long long z = (long long)(-u);
  /*@ assert y == 0ULL; */
  /*@ assert z == 4294967295LL; */
  return (int)(y + (unsigned long long)z);
}
