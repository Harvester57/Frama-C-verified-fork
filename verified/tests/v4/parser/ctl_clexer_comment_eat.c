int main(void) {
  int x = 0;
  /* @ */ x = 1; /* end */
  /* @ */ /*@ assert \false; */
  return x;
}
