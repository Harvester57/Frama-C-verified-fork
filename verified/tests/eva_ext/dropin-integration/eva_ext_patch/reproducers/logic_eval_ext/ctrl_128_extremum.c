double t[20];
int main(void) {
  for (int i = 0; i < 20; i++) t[i] = i * 0.5;
  /* Control: same extended \max on a real-valued body read from memory. */
  /*@ check n3: \max(0, 19, \lambda integer i; t[i]) <= 9.5; */
  /* Control: integer-valued body. */
  /*@ check n9: \max(0, 19, \lambda integer i; i / 2) == 9; */
  return 0;
}
