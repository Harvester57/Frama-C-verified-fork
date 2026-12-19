// DEFECT: bug_43_real_const_long_double_suffix
// ISSUE: 43
// ROLE: bug
// ACSL: fail (or rejected as unsupported suffixed long double)
// OBSERVED_STOCK: pass (0.1L silently parsed by __gmpq_set_str as 0)
int main(void) {
  /*@ assert 0.1L == 0; */
  return 0;
}
