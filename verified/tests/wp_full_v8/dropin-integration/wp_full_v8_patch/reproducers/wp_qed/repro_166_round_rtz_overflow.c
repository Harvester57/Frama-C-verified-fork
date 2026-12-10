/* Reproducer: cfloat.mlw round_float(\ToZero, 2^128) overflows to +inf
 * instead of clamping to finite FLT_MAX per IEEE-754 RTZ. */
/*@ lemma bad_rtz_overflow: \is_plus_infinity(\round_float(\ToZero, 340282366920938463463374607431768211456.0)); */
