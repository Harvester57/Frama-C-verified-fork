/* Workload exercising Cil_core_rocq (api_ik_size, api_ik_align,
   api_ik_signed, api_integer_promotion, api_usual_arith_conv,
   api_long_to_double_bits, api_double_to_int, api_bool_of_double_bits,
   api_struct_align, api_union_size).
   Run: frama-c -no-unicode -eva cil_types_layout.c */

#include <stdbool.h>
#include <stddef.h>

struct S {
  char c;
  int a : 5;
  unsigned int b : 15;
  long l;
};

union U {
  char buf[5];
  int x;
  double d;
};

union __attribute__((packed)) UPacked {
  char buf[9];
  long l;
};

union __attribute__((packed, aligned(2))) UReduced {
  char buf[9];
  long l;
};

int main(void) {
  /* Constant float/int casts folded by Cil.constFold */
  double d1 = (double)9007199254740993LL;
  /*@ assert d1 == 9007199254740992.0; */
  int i1 = (int)42.75;
  _Bool b1 = (_Bool)0.5;
  _Bool b2 = (_Bool)(-0.0);

  /* Promotions, usual arithmetic conversions, struct/union layout */
  unsigned short us = 10;
  signed char sc = -3;
  long r = us + sc;
  size_t sz_s = sizeof(struct S);
  size_t al_s = _Alignof(struct S);
  size_t sz_u = sizeof(union U);
  size_t sz_up = sizeof(union UPacked);
  size_t al_up = _Alignof(union UPacked);
  size_t sz_ur = sizeof(union UReduced);
  size_t al_ur = _Alignof(union UReduced);
  /*@ assert sz_up == 9; */
  /*@ assert al_up == 1; */
  /*@ assert sz_ur == 10; */
  /*@ assert al_ur == 2; */

  return (int)(r + (long)i1 + (long)b1 + (long)b2 + (long)sz_s + (long)al_s
               + (long)sz_u + (long)sz_up + (long)al_up + (long)sz_ur + (long)al_ur
               + (d1 > 0.0 ? 1 : 0));
}
