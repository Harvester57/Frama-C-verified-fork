int main(void) {
  char c = 0;
  int n = (int)sizeof(+c);
  /*@ assert acsl_says_1: sizeof(+c) == 1; */
  /*@ assert c_says_4: n == sizeof(int); */
  return n;
}
