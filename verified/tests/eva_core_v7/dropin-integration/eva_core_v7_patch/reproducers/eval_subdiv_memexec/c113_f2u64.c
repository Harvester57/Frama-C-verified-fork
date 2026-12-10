int main(void) {
  float f = 1.5f;
  unsigned long long u = (unsigned long long)f;
  /*@ assert u == 1; */
  return (int)u;
}
