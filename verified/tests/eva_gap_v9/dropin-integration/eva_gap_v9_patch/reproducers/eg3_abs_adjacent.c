int main(void) {
  volatile char *p = (volatile char *)0x1010;
  *p = 42;
  char c = *(char *)0x1010;
  return c;
}
