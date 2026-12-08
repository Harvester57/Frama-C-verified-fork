/* Issue #193: RTE float_to_int ignores enum destination types.
 * Native RTE emits no float_to_int alarm on (enum E)d; verified RTE emits it. */
enum E { A = 0, B = 1 };

enum E f(double d) {
  return (enum E)d;
}
