struct S {
  volatile unsigned char v : 5;
  unsigned char a : 3;
  int extra;
};

struct S s;

int main(void) {
  unsigned char *p = (unsigned char *)&s;
  *p = 0;
  unsigned char r = *p;
  /*@ assert ctl_vol_zero: r == 0; */
  return r;
}
