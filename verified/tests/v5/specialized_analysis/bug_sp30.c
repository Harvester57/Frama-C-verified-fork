int rd_int(volatile int *p) {
  (void)p;
  return 42;
}
volatile int * volatile p;
//@ volatile *p reads rd_int;
int main(void) {
  volatile int *q = p;
  return *q;
}
