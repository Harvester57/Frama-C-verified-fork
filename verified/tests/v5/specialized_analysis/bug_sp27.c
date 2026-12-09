void main(int c) {
  int i = 0;
  for (i = 0; i < 10; i++) {
    goto skip;
    while (1) {
      if (c) goto skip;
    }
  skip:
    ;
  }
}
