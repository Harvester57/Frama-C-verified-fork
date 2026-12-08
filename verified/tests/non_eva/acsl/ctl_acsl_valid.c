/* Control: valid ACSL pxor, (_Bool)1 == 1, and exact float literal 0.5. */
void f(int x) {
  /*@ assert C1: \true ^^ (x != x); */
  /*@ assert C2: (_Bool)1 == 1; */
  /*@ assert C3: (double)0.5 == 0.5; */
}
