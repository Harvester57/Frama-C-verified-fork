/*@
  behavior b1:
    assumes x >= 0;
    ensures \result >= 0;
  behavior b2:
    assumes x <= 10;
    ensures \result <= 10;
*/
int clamp_two_bhv(int x);

void opaque_no_assigns(void);

int main(void) {
  int acc = 0;
  for (int i = 0; i < 8; i++) {
    int y = clamp_two_bhv(5);
    opaque_no_assigns();
    acc += y + i;
  }
  return acc;
}
