int x;
int main(void) {
  x = 5;
  /*@ assert x == 5; */
  x = 0;
  return x;
}
