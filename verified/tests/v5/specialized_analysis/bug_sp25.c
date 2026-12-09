int reset(void) {
  return 0;
}
void main(void) {
  for (int i = 0; i < 10; i++) {
    i = reset();
  }
}
