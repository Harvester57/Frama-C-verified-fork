static unsigned char g_byte = 0u;
static void take_byte(unsigned char b) {
  /*@ assert b == 2u; */
  g_byte = b;
}
int main(void) {
  unsigned char x = 250u;
  unsigned char y = (unsigned char)(x + 8u);
  take_byte(y);
  /*@ assert g_byte == 2u; */
  return (int)g_byte;
}
