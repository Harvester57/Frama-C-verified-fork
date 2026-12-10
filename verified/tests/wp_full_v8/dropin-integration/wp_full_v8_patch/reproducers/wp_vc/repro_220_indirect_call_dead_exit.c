#include <stdlib.h>
int g;
/*@ assigns \nothing;
    exits \true;
    ensures \false; */
void die(void) { exit(1); }

void (*fp)(void) = die;

/*@ requires fp == &die;
    assigns g;
    exits never: \false;
    terminates \true;
*/
void f(void) {
  g = 1;
  fp();
}
int main(void) { f(); return 0; }
