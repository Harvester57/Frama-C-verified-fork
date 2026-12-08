/* Control: large zero-initialized array of structs overwritten in a loop.
 * With -eva-auto-loop-unroll 0, cvalue leaves vx == 1 && vy == 2 Unknown;
 * native multidim and verified-multidim both prove Valid. */
#include <__fc_builtin.h>

#define N 200
struct Pair { int x; int y; };

int main(void) {
  struct Pair t[N] = {{0}};
  for (int i = 0; i < N; i++) {
    t[i].x = 1;
    t[i].y = 2;
  }
  int k = Frama_C_interval(0, N - 1);
  int vx = t[k].x;
  int vy = t[k].y;
  /*@ assert vx == 1 && vy == 2; */
  return vx + vy;
}
