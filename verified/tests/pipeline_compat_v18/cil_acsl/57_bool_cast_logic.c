/* Reproducer for #57 (pub/frama-c#2832, !72): Cil.fitsInInt /
 * Cil.truncateInteger64 treat IBool as 8-bit unsigned (0..255), dropping
 * (_Bool) casts on 2..255 and wrapping 256 to 0 instead of 1. */
enum E { E2 = 2 };

void f(void) {
  /*@ assert bad_bool_cast: (_Bool)2 == 2; */
  /*@ assert bad_bool_enum: (_Bool)E2 == 2; */
}
