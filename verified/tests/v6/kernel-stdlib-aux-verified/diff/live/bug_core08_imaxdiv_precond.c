#include <inttypes.h>

int main(void) {
  imaxdiv_t d = imaxdiv(0, -1);
  return (int)d.quot;
}
