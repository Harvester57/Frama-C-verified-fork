volatile int nd;
int main(void) {
  int s = nd;
  if (s >= 0) {
    /*@ check ctl: -(s + 0) - 1 < 0; */
    return 1;
  }
  return 0;
}
