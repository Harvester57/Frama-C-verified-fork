typedef struct { int x; } TS;
struct Plain { int x; };
TS ts_glob;
struct Plain plain_glob;
const int cx_glob = 1;
int main(void) {
  double a = 0.0;
  double b = -0.0;
  double c = 1.0;
  return (int)(a + b + c) + ts_glob.x + plain_glob.x;
}
