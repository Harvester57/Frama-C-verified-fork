/* Reproducer for #339: nested parentheses and brackets inside an ACSL ternary
   condition/branch must pop exactly ONE lexer state frame on ')' / ']' / '}',
   so the ternary ':' is still lexed as COLON2 and subsequent behavior ':' is
   lexed as COLON. */

/*@
  requires c == 0 || c == 1;
  behavior b_true:
    assumes c == 1;
    ensures \result == (c ? ((a + 1)) : (b + 2));
  behavior b_false:
    assumes c == 0;
    ensures \result == (c ? (a) : ((b + 2)));
  complete behaviors;
  disjoint behaviors;
*/
int f339(int c, int a, int b) {
  /*@ assert (c ? ((a + 1)) : (b + 2)) == (c ? (a + 1) : (b + 2)); */
  if (c) return a + 1;
  return b + 2;
}
