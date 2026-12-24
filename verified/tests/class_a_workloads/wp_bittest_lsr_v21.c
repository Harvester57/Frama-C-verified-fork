/*@ lemma bt_non_pow2: ((5 & (1 << 2)) != 0); */

/*@ requires (x << 2) == 8;
    ensures x == 2; */
int f_lsr_eq(int x) {
  return x;
}
