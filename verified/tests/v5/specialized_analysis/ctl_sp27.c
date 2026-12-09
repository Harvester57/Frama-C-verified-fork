void main(int c) {
  (void)c;
  int i = 0;
  for (i = 0; i < 10; i++) {
    goto skip;
  skip:
    ;
  }
}
