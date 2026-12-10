/*@ ensures \result == 42; */
int loop(void) { while (1); }
int main(void) {
  int x = 0;
  if (x != 0) {
    /*@ assert 1 == 0; */
  }
  return loop();
}
