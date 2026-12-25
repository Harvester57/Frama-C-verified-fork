/* Workload exercising Eacsl_core_rocq (api_itv_quot, api_itv_shr,
   api_f64_is_nan, api_f64_lt_real) in plugins/e-acsl/src/analyses/interval.ml.
   Run: frama-c -no-unicode -e-acsl eacsl_interval_float.c */

int main(void) {
  int a = 42;
  int b = 5;
  int big = 2147483647;
  int q = a / b;
  int s = a >> 2;
  /*@ assert a / b == 8; */
  /*@ assert \let m = 2147483647; (m / b) <= 2147483647; */
  /*@ assert \let m64 = 9223372036854775807; (m64 / b) <= 9223372036854775807; */
  /*@ assert (a >> 2) == 10; */
  /*@ assert (a + b) / 2 >= 0; */
  /*@ assert 0.1 + 0.2 > 0.0; */
  /*@ assert 0.5 + 0.5 == 1.0; */
  return q + s;
}
