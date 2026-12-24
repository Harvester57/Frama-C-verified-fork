struct Big {
  int a[64];
};

/*@ ensures \result == 1; */
int f_acst_aset(void) {
  struct Big s1 = { { 0 } };
  struct Big s2 = { { 0 } };
  s1.a[0] = 1;
  /*@ assert s1 != s2; */
  return s1.a[0];
}
