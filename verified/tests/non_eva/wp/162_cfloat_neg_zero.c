/* Issue #162: WP Cfloat collapses -0.0f to +0.0f through Q.zero, proving false
 * \is_plus_infinity(1.0f / (-0.0f)) and 1.0f / ((-1.0f) * 0.0f) Valid. */
/*@ ensures \is_plus_infinity(\result); */
float f_neg_zero(void) {
  return 1.0f / (-0.0f);
}

/*@ ensures \is_plus_infinity(\result); */
float f_mul_neg_zero(void) {
  return 1.0f / ((-1.0f) * 0.0f);
}
