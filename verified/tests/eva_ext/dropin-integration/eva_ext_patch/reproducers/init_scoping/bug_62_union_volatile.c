union U { char c; volatile int i; };
union U u;
int main(void) {
  int r = u.i;
  /*@ assert r == 0; */
  return r;
}
