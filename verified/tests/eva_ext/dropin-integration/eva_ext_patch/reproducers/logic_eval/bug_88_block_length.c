int a[4];
int main(void) {
  int *p = a;
  /*@ check c: \block_length(p) % sizeof(int) == 0; */
  return *p;
}
