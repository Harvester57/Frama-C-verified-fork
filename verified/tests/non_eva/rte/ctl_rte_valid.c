/* Control: safe float-to-int typedef cast and safe shift proved Valid by WP+RTE. */
typedef int myint;

/*@ requires 0.0 <= d <= 100.0; */
myint safe_cast(double d) {
  return (myint)d;
}

int safe_shift(void) {
  return 1 << 3;
}
