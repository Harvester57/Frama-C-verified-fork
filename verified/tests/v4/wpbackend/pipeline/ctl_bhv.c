/*@ behavior A: assumes x > 0;
    behavior B: assumes x <= 0; */
int f(int x) {
  /*@ for A: assert posA: x > 0; */
  /*@ for B: assert posB: x > 0; */
  return x;
}
