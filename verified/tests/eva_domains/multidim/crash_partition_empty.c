/* Crash 2 (Multidim_core): array_partition with i == 0 on global array builds
 * empty-only segmentation; next update i = 1 trips Assert_failure at segmentation.ml:517. */
int a[8];

int main(void) {
  int i = 0;
  /*@ array_partition a, 0, i; */
  i = 1;
  int r = a[0];
  /*@ assert r == 0; */
  return r;
}
