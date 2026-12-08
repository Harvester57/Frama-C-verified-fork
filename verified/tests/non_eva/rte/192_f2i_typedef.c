/* Issue #192: RTE float_to_int ignores typedef destination types.
 * Native RTE emits no float_to_int alarm on (myint)d; verified RTE emits it. */
typedef int myint;

myint f(double d) {
  return (myint)d;
}
