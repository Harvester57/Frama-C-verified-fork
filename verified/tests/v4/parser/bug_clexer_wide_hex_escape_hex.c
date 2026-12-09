int main(void) {
  const char *s1 = "\X41";
  const char *s2 = "\x10000000000000041";
  int c = '\x8000000000000000';
  /*@ assert upper_x_is_A: s1[0] == 65; */
  /*@ assert wrap_str_is_A: s2[0] == 65; */
  /*@ assert wrap_chr_is_0: c == 0; */
  return (int)(unsigned char)s1[0];
}
