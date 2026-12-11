/* Precision & soundness C99 Eva test for residual #7 (weak isotropic writes)
   and Trap #8 (precise bitwise interval operations). */
volatile int nondet;

int main(void) {
  int a = nondet;
  int b = nondet;
  //@ assert 0 <= a <= 15;
  //@ assert 0 <= b <= 7;
  int c_and = a & b;        /* Trap #8: must stay in [0..7] */
  int c_or  = (a & 3) | 8;  /* Trap #8: must stay in [8..11] */
  int c_xor = (a & 3) ^ 4;  /* Trap #8: must stay in [4..7] */

  /* Residual #7 / offsetmap.i:90 precision check */
  int x = 257;
  int idx = nondet;
  //@ assert 0 <= idx <= 3;
  char *p = (char *)&x + idx;
  *p = 0;

  return c_and + c_or + c_xor + x;
}
