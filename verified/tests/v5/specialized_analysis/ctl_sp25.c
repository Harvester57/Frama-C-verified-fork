void reset_p(int *p) {
  *p = 0;
}
void main(void) {
  for (int i = 0; i < 10; i++) {
    reset_p(&i);
  }
}
