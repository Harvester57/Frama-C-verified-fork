struct S {
  unsigned char a : 3;
  volatile unsigned char v : 5;
  int extra;
};

struct S s;

int main(void) {
  unsigned char *p = (unsigned char *)&s;
  *p = 0;
  unsigned char r = *p;
  /*@ assert bug_vol_zero: r == 0; */
  return r;
}
