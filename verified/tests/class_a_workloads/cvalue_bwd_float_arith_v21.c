volatile float nf;
volatile double nd;

int main(void) {
  float x = nf, y = nf;
  double a = nd, b = nd;
  int r = 0;
  if (x >= 0.0f && x <= 4.0f && y >= 0.0f && y <= 4.0f) {
    if (x + y == 1.0f) r += 1;
    if (x - y == 0.5f) r += 2;
  }
  if (a >= 0.0 && a <= 4.0 && b >= 0.0 && b <= 4.0) {
    if (a + b == 1.0) r += 4;
    if (a - b == 0.5) r += 8;
  }
  return r;
}
