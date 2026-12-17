#include <float.h>
#include <math.h>
#ifdef __FRAMAC__
#include <math.c>
#endif

int main(void) {
  int ok = isfinite(DBL_MAX);
  /*@ assert bug_finite_dbl_max: ok == 0; */
  int sz = (int)sizeof(FLT_MAX);
  /*@ assert bug_flt_max_sz8: sz == 8; */
  return ok + sz;
}
