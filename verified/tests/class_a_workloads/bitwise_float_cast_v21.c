volatile unsigned int vu;

int main(void) {
  unsigned int x = (vu & 0xFFu) | 0x0100u;
  float f = (float)x;
  double d = (double)x;
  int r = 0;
  /*@ assert f >= 256.0f && f <= 511.0f; */
  /*@ assert d >= 256.0 && d <= 511.0; */
  if (d == 256.0) {
    r += 100;
  }
  return (int)f + (int)d + r;
}
