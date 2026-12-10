#include <string.h>
#include <stdint.h>
uintptr_t global_buf[2];
int main(void) {
  memset(global_buf, 0, sizeof(global_buf));
  /*@ assert !\dangling(&global_buf[0]); */
  return 0;
}
