/* Passing control for #56: 0.5 and 1.25 are exact in single precision. */
void f(void) {
  /*@ assert exact_half: (float)0.5 == 0.5; */
  /*@ assert exact_quarter: (float)1.25 == 1.25; */
}
