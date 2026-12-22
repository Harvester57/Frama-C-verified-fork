/* Genuine C99 workload exercising verified Eva domain narrowing (multi-behavior
   specification narrowing across distinct, intersecting post-states for all 5
   narrowing domains including verified-sign), domain pretty-printing
   (Frama_C_dump_each including verified-gauges MultipleIterations loop stats),
   sign assume_non_zero on division, multidim indexed array_partition
   (api_glue_co_eval_exp), gauges top_preserve_loops under assigns \everything,
   and dynamic widen hints.

   Target CLI:
     frama-c -no-unicode -eva \
       -eva-domains cvalue,verified-sign,verified-equality,verified-symbolic-locs,verified-taint,verified-octagon,verified-gauges,verified-bitwise,verified-multidim \
       -eva-msg-key d-verified-sign,d-verified-symbolic-locs,d-verified-taint,d-verified-gauges \
       -eva-slevel 4 verified_domains_narrow_and_dump.c
*/

#include <stdint.h>

volatile int nondet_sensor;
int g_sign;
int g_s1;
int g_s2;
int g_a;
int g_b;
int g_eq;
int g_oct;
int g_t1;
int g_t2;
int g_arr[4];

/*@
  requires \valid(out);
  assigns g_sign, g_s1, g_s2, g_eq, g_oct, g_t1, g_t2, g_arr[0..3], *out;
  behavior b_pos_x:
    assumes x >= 0;
    assigns g_sign, g_s1, g_eq, g_oct, g_t1, g_arr[0..3], *out;
    assigns g_t1 \from secret;
    ensures g_sign >= 1 && g_sign <= 10;
    ensures g_eq == g_a;
    ensures g_oct == g_a + 1;
    ensures g_arr[0] == 1;
    ensures *out == g_sign;
  behavior b_neg_x:
    assumes x < 0;
    assigns g_sign, g_s1, g_eq, g_oct, g_t1, g_arr[0..3], *out;
    assigns g_t1 \from secret;
    ensures g_sign >= 2 && g_sign <= 8;
    ensures g_eq == g_a;
    ensures g_oct == g_a + 1;
    ensures g_arr[0] == 1;
    ensures *out == g_sign;
  behavior b_pos_y:
    assumes y >= 0;
    assigns g_sign, g_s2, g_eq, g_oct, g_t2, g_arr[0..3], *out;
    assigns g_t2 \from secret;
    ensures g_sign >= 0 && g_sign <= 20;
    ensures g_eq == g_b;
    ensures g_oct == g_b + 1;
    ensures g_arr[1] == 2;
    ensures *out == g_sign;
  behavior b_neg_y:
    assumes y < 0;
    assigns g_sign, g_s2, g_eq, g_oct, g_t2, g_arr[0..3], *out;
    assigns g_t2 \from secret;
    ensures g_sign >= 0 && g_sign <= 15;
    ensures g_eq == g_b;
    ensures g_oct == g_b + 1;
    ensures g_arr[1] == 2;
    ensures *out == g_sign;
  complete behaviors b_pos_x, b_neg_x;
  complete behaviors b_pos_y, b_neg_y;
*/
extern int sensor_calibrate(int x, int y, int secret, int *out);

extern void clobber_everything(void);

/*@ assigns *p; */
extern void clobber_ptr(int *p);

int * volatile g_volatile_ptr;

extern int *get_unknown_ptr(void);

static int bw_mix(int a, int b) {
  int r = ((a ^ b) & 0xff) | ((a >> 1) & 0x7f);
  return r + (b & 0x0f);
}

int main(void) {
  int x = nondet_sensor;
  int y = nondet_sensor;
  int out = 0;
  int secret = nondet_sensor;

  /* Positive g_s1 and g_s2 so set 1 kills g_s1 (preserving g_s2=Pos) and set 2
     kills g_s2 (preserving g_s1=Pos) -> distinct verified-sign states for narrow */
  g_s1 = 5;
  g_s2 = 7;

  /* Intersecting ranges {4, 5} and {5, 6} so narrowing yields a non-bottom state */
  g_a = nondet_sensor ? 4 : 5;
  g_b = nondet_sensor ? 5 : 6;

  /*@ taint secret; */
  if (secret > 0) {
    g_sign = 1;
    g_eq = g_a;
    g_oct = g_a + 1;
  } else {
    g_sign = -1;
    g_eq = g_b;
    g_oct = g_b + 1;
  }

  /* Symbolic location alias + multi-behavior narrowing across all 5 domains */
  int *p_eq = &g_eq;
  *p_eq = g_oct;
  Frama_C_domain_show_each(g_eq, g_oct, g_t1, secret);
  int status = sensor_calibrate(x, y, secret, &out);

  /* Memexec repeated helper calls */
  int m1 = bw_mix(x & 0x3f, y & 0x3f);
  int m2 = bw_mix(x & 0x3f, y & 0x3f);

  /* Division by unknown integer triggers verified-sign assume_non_zero */
  int denom = nondet_sensor;
  int q = 0;
  if (denom >= -5 && denom <= 5) {
    q = 100 / (denom ? denom : 1);
  }
  int raw_q = (denom != 0) ? (42 / denom) : 0;

  /* 2D array segmentation triggers verified-multidim api_glue_co_eval_exp */
  int mat[2][20] = {{0}};
  int row = nondet_sensor ? 0 : 1;
  /*@ array_partition mat[row], 0, 10, 20; */
  for (int i = 0; i < 20; i++) {
    /*@ split i >= 10; */
    if (i < 10) {
      mat[row][i] = i + 1;
    } else {
      mat[row][i] = 20 - i;
    }
  }

  /* Dump domain states inside a loop with MultipleIterations + assigns \everything
     (triggers verified_gauges.kill_ploc -> Error_Top -> api_gauges_top_preserve_loops) */
  union {
    unsigned short h[2];
    unsigned int u;
  } bw_u;
  bw_u.h[0] = (unsigned short)(x & 0xff);
  bw_u.h[1] = (unsigned short)(y & 0xff);
  unsigned int bw_packed = bw_u.u;
  int *up = get_unknown_ptr();
  int acc = 0;
  /*@ loop widen_hints *up, 10; */
  for (int k = 0; k < 20; k++) {
    acc += k + (int)(bw_packed & 1U);
    if (k == 10 && secret > 10) {
      Frama_C_dump_each();
    }
    if (nondet_sensor == 9) {
      clobber_everything();
      clobber_ptr(g_volatile_ptr);
    }
  }

  return status + m1 + m2 + q + raw_q + mat[0][0] + mat[1][15] + acc + out + g_t1 + g_t2 + g_s1 + g_s2;
}
