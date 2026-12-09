/*@ behavior A: assumes x > 0;
    behavior B: assumes x <= 0; */
int f(int x) {
  /*@ for A, B: assert pos: x > 0; */
  return x;
}
