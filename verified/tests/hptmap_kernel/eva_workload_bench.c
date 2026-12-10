/* Deterministic multi-function C workload exercising Frama-C Eva's
   Hptmap-heavy Cvalue.Model, Locations.Zone, Lmap, and Base.Hptset across
   many globals, locals, arrays, pointers, branches, and loops. */
#include <stdint.h>

#define N 64

static int g_a[N], g_b[N], g_c[N];
static int g_s0, g_s1, g_s2, g_s3, g_s4, g_s5, g_s6, g_s7;
static int g_t0, g_t1, g_t2, g_t3, g_t4, g_t5, g_t6, g_t7;
static int g_u0, g_u1, g_u2, g_u3, g_u4, g_u5, g_u6, g_u7;
static int g_v0, g_v1, g_v2, g_v3, g_v4, g_v5, g_v6, g_v7;

static int clamp_int(int x, int lo, int hi) {
  if (x < lo) return lo;
  if (x > hi) return hi;
  return x;
}

static void init_arrays(int seed) {
  for (int i = 0; i < N; i++) {
    g_a[i] = clamp_int((seed + i * 3) & 255, 0, 255);
    g_b[i] = clamp_int((seed * 2 + i * 5) & 255, 0, 255);
    g_c[i] = 0;
  }
}

static int step_filter(int *dst, const int *src1, const int *src2, int mode) {
  int acc = 0;
  for (int i = 1; i < N - 1; i++) {
    int v;
    if (mode == 0) {
      v = (src1[i - 1] + 2 * src1[i] + src1[i + 1]) / 4;
    } else if (mode == 1) {
      v = (src1[i] + src2[i]) / 2;
    } else {
      v = src1[i] - src2[i];
      if (v < 0) v = -v;
    }
    dst[i] = clamp_int(v, 0, 512);
    acc += dst[i];
  }
  return acc;
}

static void update_bank(int k, int val) {
  int v = clamp_int(val, -1000, 1000);
  switch (k & 7) {
    case 0: g_s0 += v; g_t0 = g_s0 ^ k; g_u0 = g_t0 + 1; g_v0 = g_u0 - 1; break;
    case 1: g_s1 += v; g_t1 = g_s1 ^ k; g_u1 = g_t1 + 1; g_v1 = g_u1 - 1; break;
    case 2: g_s2 += v; g_t2 = g_s2 ^ k; g_u2 = g_t2 + 1; g_v2 = g_u2 - 1; break;
    case 3: g_s3 += v; g_t3 = g_s3 ^ k; g_u3 = g_t3 + 1; g_v3 = g_u3 - 1; break;
    case 4: g_s4 += v; g_t4 = g_s4 ^ k; g_u4 = g_t4 + 1; g_v4 = g_u4 - 1; break;
    case 5: g_s5 += v; g_t5 = g_s5 ^ k; g_u5 = g_t5 + 1; g_v5 = g_u5 - 1; break;
    case 6: g_s6 += v; g_t6 = g_s6 ^ k; g_u6 = g_t6 + 1; g_v6 = g_u6 - 1; break;
    default: g_s7 += v; g_t7 = g_s7 ^ k; g_u7 = g_t7 + 1; g_v7 = g_u7 - 1; break;
  }
}

static int reduce_bank(void) {
  int r = 0;
  r += g_s0 + g_s1 + g_s2 + g_s3 + g_s4 + g_s5 + g_s6 + g_s7;
  r += g_t0 + g_t1 + g_t2 + g_t3 + g_t4 + g_t5 + g_t6 + g_t7;
  r += g_u0 + g_u1 + g_u2 + g_u3 + g_u4 + g_u5 + g_u6 + g_u7;
  r += g_v0 + g_v1 + g_v2 + g_v3 + g_v4 + g_v5 + g_v6 + g_v7;
  return r;
}

int main(int argc) {
  int seed = clamp_int(argc, 0, 16);
  init_arrays(seed);
  int total = 0;
  for (int iter = 0; iter < 12; iter++) {
    int mode = (iter + seed) % 3;
    int s1 = step_filter(g_c, g_a, g_b, mode);
    int s2 = step_filter(g_a, g_c, g_b, (mode + 1) % 3);
    int s3 = step_filter(g_b, g_a, g_c, (mode + 2) % 3);
    update_bank(iter, (s1 - s2) / 64);
    update_bank(iter + 3, (s2 - s3) / 64);
    total += clamp_int((s1 + s2 + s3) / 256, -500, 500);
  }
  return clamp_int(total + reduce_bank(), -100000, 100000);
}
