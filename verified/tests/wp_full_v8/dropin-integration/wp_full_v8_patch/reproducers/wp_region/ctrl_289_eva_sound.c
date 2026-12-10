int a[4];
int main(void) {
  int *p = &a[0];
  int *q = &a[2];
  //@ assert A: \separated(p, q);
  //@ assert B: \valid_read(p);
  return 0;
}
