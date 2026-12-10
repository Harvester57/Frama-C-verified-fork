/* Control for #204: non-volatile const global is substituted to 5. */
#include "../show.h"
const int sw = 5;
int read_sw(void) { return sw; }
int main(void)
{
  SHOW(h, read_sw());
  return 0;
}
