/* Genuine C99 + ACSL workload analyzed by the E-ACSL plug-in (-e-acsl),
   exercising memory tracking on function/statement contracts (\valid,
   \initialized), GMP arbitrary-precision integer arithmetic, rational/real
   casts and real literal parsing, and floating-point literal comparisons.

   Target CLI:
     frama-c -no-unicode -e-acsl -machdep x86_64 eacsl_contracts_gmp_float.c
*/

/*@
  requires \valid(dst);
  requires \initialized(src);
  requires -1000000 <= *src <= 1000000;
  ensures *dst == *src + 1;
  assigns *dst;
*/
void inc_cell(const int *src, int *dst) {
  *dst = *src + 1;
}

int main(void) {
  int a = 2000000000;
  int b = 1000000000;
  int x = 10;
  int y = 0;

  /* Statement contract with memory predicates */
  /*@
    requires \valid(&y);
    ensures y == 11;
    assigns y;
  */
  inc_cell(&x, &y);

  /* GMP arbitrary-precision integer arithmetic in ACSL */
  /*@ assert a + b == 3000000000; */

  /* Real literal parsing and rational cast decisions in E-ACSL */
  double d = 1.5;
  float f = 0.25f;
  /*@ assert (real)d == 1.5; */
  /*@ assert 0.25 + (real)x > 10.0; */
  /*@ assert f == 0.25f; */
  /*@ assert (f == 0.25f ? f : 0.0f) >= 0.0; */
  /*@ assert d == 1.5; */

  return y - 11;
}
