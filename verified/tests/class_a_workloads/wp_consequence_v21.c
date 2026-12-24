/*@ requires (a > 0 || b > 0);
    ensures ((a > 0 || b > 0) || c > 0) && (a > 0 ==> (a > 0 || d > 0)); */
void f_conseq(int a, int b, int c, int d) {
  (void)a;
  (void)b;
  (void)c;
  (void)d;
}
