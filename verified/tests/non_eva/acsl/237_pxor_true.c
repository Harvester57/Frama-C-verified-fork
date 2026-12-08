/* Issue #237: Logic_const.pxor simplifies \true ^^ q and q ^^ \true to \true
 * instead of !q, making WP prove false assertions Valid. */
void f(int x) {
  /*@ assert A: \true ^^ (x == x); */
  /*@ assert B: (x == x) ^^ \true; */
}
