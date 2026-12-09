int main(void) {
  int check = 1;
  /*@ assert check ? 1 == 1 : 0 == 1; */
  /*@ assert lbl: 1 == 1; */
  return check;
}
