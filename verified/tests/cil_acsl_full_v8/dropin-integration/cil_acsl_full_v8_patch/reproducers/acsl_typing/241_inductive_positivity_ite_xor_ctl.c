/* Control for #241: strictly positive inductive definition is accepted cleanly. */
/*@ inductive Even(integer x) {
      case zero: Even(0);
      case step: \forall integer y; (y >= 0 ? Even(y) : \false) ==> Even(y + 2);
    }
*/
int main(void) { return 0; }
