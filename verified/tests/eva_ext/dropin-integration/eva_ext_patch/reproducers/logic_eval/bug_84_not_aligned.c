volatile int nondet;
int t[2];
int main(void) {
  char *p = nondet ? (char *)t : (char *)t + 1;
  /*@ assert a: !\aligned(p, 4); */
  /*@ check c: p == (char *)t + 1; */
  return (int)(p - (char *)t);
}
