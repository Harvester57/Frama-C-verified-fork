/* Issue #241: non-positive inductive definitions using if-condition (pred/term),
   xor operand, and conclusion-level if condition must all be rejected. */
/*@ inductive P1(integer x) {
      case c: \forall integer y; (P1(y) ? \false : \true) ==> P1(y);
    }
*/
/*@ inductive P2(integer x) {
      case c: \forall integer y; (P2(y) ? 0 : 1) == 1 ==> P2(y);
    }
*/
/*@ inductive P3(integer x) {
      case c: \forall integer x; P3(0) ? P3(1) : P3(0);
    }
*/
/*@ inductive P4(integer x) {
      case c: \forall integer y; (P4(y) ^^ \true) ==> P4(y);
    }
*/
int main(void) { return 0; }
