#include <inttypes.h>

int main(void) {
  imaxdiv_t d = imaxdiv(7, -2);
  /*@ assert ctl_imaxdiv_ok: d.quot == -3 || d.quot <= 0; */
  return (int)d.quot;
}
