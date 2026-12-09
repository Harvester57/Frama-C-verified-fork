/*@ behavior b:
      assumes flag == 1;
*/
int f(int flag, int x) {
  if (flag == 1 && x <= 0) return 0;
  /*@ for b: assert A_guard: x > 0; */
  int y = 1;
  /*@ assert A_false: x > 0; */
  return y;
}
int main(int c) {
  return f(c ? 1 : 0, c ? 5 : -5);
}
