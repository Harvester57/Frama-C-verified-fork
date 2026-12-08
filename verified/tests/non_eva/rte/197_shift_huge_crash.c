/* Issue #197: RTE shift_overflow_assertion materializes 1LL << 0x7fffffffffffffffLL
 * via Z.shift_left_z and crashes with uncaught Z.Overflow. */
long long h(void) {
  return 1LL << 0x7fffffffffffffffLL;
}
