/* Reproducer: wp/MemVar.ml loc_compare returns True on < for distinct vars
 * in both directions, proving &x < &y && &y < &x. */
int x, y;
/*@ ensures &x < &y && &y < &x; */
void f(void) {
    x = 1;
    y = 2;
}
