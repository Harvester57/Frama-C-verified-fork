int main(void) {
  int chk = 1;
  /*@ assert chk ? 1 == 1 : 0 == 1; */
  /*@ assert lbl: 1 == 1; */
  return chk;
}
