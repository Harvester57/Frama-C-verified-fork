int main(void) {
  float f = 1.5f;
  unsigned __int128 u = (unsigned __int128)f;
  /*@ assert u == 1; */
  return (int)u;
}
