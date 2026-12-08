/* Issue #201: Cil.constFold double-rounds int->float casts through binary64.
 * (float)(2^54 + 2^30 + 1) rounds to 0x1.000002p54 = 18014400656965632.
 * Native -constfold double-rounds to 0x1p54 (x != 18014400656965632LL);
 * verified single-rounds via Cil_core_rocq.api_long_to_single_bits. */
int main(void) {
  long long x = (long long)(float)18014399583223809LL;
  /*@ assert x == 18014400656965632LL; */
  return (int)(x == 18014400656965632LL);
}
