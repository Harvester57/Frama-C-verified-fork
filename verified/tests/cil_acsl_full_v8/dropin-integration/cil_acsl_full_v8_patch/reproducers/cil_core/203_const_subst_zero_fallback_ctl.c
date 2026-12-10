/* Control for #203: constant in-bounds indices of const globals are substituted. */
#include "../show.h"
const int tab[3] = { 10, 20, 30 };
const int m2[2][2] = { { 1, 2 }, { 3, 4 } };
int main(void)
{
  SHOW(a, tab[1]);
  SHOW(c, m2[1][1]);
  return 0;
}
