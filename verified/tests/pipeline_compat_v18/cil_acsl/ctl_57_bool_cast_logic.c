/* Passing control for #57: (_Bool)0 == 0, (_Bool)1 == 1, and (_Bool)E1 == 1
 * hold on both stock and fixed Frama-C. */
enum E { E1 = 1 };

void f(void) {
  /*@ assert ok_bool_0: (_Bool)0 == 0; */
  /*@ assert ok_bool_1: (_Bool)1 == 1; */
  /*@ assert ok_bool_enum: (_Bool)E1 == 1; */
}
