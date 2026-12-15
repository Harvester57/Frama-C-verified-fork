/* run.config
   DONTRUN:
*/

/* run.config_qualif
   DEPS: @PTEST_DEPS@ @WP_SESSION@/script/*lemma_*.json
   OPT: -wp-prover script,Alt-Ergo -wp-timeout 1 @USING_WP_SESSION@
*/

typedef unsigned int uint;
typedef unsigned short ushort;

/*@
  lemma j_incr_char:
    \forall uint ui, char c;
    0 <= ui <= 1000 && 0 <= ui + c <= 1000 ==>
      ui + c == (uint)(ui + (uint)(c)) ;
*/

/*@
  lemma j_incr_short:
    \forall uint ui, short s;
    0 <= ui <= 1000 && 0 <= ui + s <= 1000 ==>
      ui + s == (uint)(ui + (uint)(s)) ;
*/

/* Each lemma is proved with the Wp.overflow tactic applied on its cast.
   In the Lower case (v < min), the cast must wrap around into [min, max]. */

/* False: (unsigned long long)(-1) is 2^64-1. Must not be proved. */
/*@ check lemma false_u64:
      \forall integer v; -10 <= v < 0 ==> (unsigned long long) v < 100; */

/* False: (signed char)(-129) is 127. Must not be proved. */
/*@ check lemma false_s8:
      \forall integer v; -200 <= v < -128 ==> (signed char) v < -128; */

/* Lower case, v - min is not a multiple of the range length. */
/*@ check lemma wrap_u64:
      \forall integer v; -10 <= v < 0 ==>
        (unsigned long long) v == v + 18446744073709551616; */

/*@ check lemma wrap_s8:
      \forall integer v; -200 <= v < -128 ==> (signed char) v == v + 256; */

/* Lower case, v - min is a multiple of the range length: the value is min. */
/*@ check lemma multiple_s8:
      \forall integer v;
        v < -128 && (v + 128) % 256 == 0 ==> (signed char) v == -128; */

/*@ check lemma multiple_u8:
      \forall integer v; v < 0 && v % 256 == 0 ==> (unsigned char) v == 0; */

/* Upper case. */
/*@ check lemma upper_u8:
      \forall integer v; 255 < v < 512 ==> (unsigned char) v == v - 256; */
