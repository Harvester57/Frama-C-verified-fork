/* Issue #196: RTE shift_overflow_assertion uses >= instead of > on constant
 * shifts, falsely tagging valid 2147483647 << 0 as guaranteed RTE (Invalid). */
int f(void) {
  return 2147483647 << 0;
}
