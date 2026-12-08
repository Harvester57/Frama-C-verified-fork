/* Issue #165: cfloat.mlw defines 2-constructor total type sign = Positive | Negative
 * with axioms contradicting \is_NaN(x), making WP prove \false from \is_NaN(x). */
/*@ requires \is_NaN(x);
    ensures \false; */
void f(float x) {
  /*@ assert \sign(x) == \Positive || \sign(x) == \Negative; */
}
