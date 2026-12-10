/* Reproducer: wp/MemAddr.ml range drops base offset (+5) on semi-infinite range,
 * wrongly proving !\separated(a + 2, (a + 5) + (0..)). */
/*@ requires \valid(a + (0..9));
    ensures !\separated(a + 2, (a + 5) + (0..));
*/
void f(int *a) {
}
