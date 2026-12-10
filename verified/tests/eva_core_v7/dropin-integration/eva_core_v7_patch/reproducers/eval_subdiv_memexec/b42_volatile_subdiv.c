volatile unsigned char v_uc;
volatile int v_int;
volatile double v_dbl;
int g_vol_uc;
int g_vol_int;
double g_vol_dbl;
void main_volatile(void) {
  int r = (int)v_uc - (int)v_uc;
  /*@ assert r == 0; */
  g_vol_uc = r;
  g_vol_int = v_int - v_int;
  g_vol_dbl = v_dbl - v_dbl;
}
