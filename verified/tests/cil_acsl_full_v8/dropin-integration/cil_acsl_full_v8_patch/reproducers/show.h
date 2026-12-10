#ifndef CIL_ACSL_V8_SHOW_H
#define CIL_ACSL_V8_SHOW_H

#ifdef __FRAMAC__
#define SHOW(k, x) Frama_C_show_each_##k(x)
#else
#include <stdio.h>
#define SHOW(k, x) printf(#k "=%lld\n", (long long)(x))
#endif

#endif
