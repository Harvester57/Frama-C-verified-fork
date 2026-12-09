int main(void) {
  int x = 0;
  if (x == 0) goto target;
  x = 1;
  return x;
target:
  //@ assert A: \false;
  return 2;
}
