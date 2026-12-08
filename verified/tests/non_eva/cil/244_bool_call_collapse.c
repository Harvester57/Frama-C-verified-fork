/* Issue #244: cabs2cil allow_return_collapse collapses unsigned char -> _Bool
 * return temporary cast, skipping _Bool != 0 normalization (storing 2 in b1). */
unsigned char g(void) { return 2; }

int main(void) {
  _Bool b1;
  b1 = g();
  /*@ assert b1 == 1; */
  return (int)b1;
}
