/* Genuine C99 workload exercising:
     - bw_hash_offsm_or_top (Verified_bitwise.Verified_Offsm.hash via
       symbolic-locations K2V.hash and multidim Typed_memory V.hash)
     - api_lmb_top_bot_add_base (Lmap_bitwise.add_base via native bitwise
       offsm_domain.overwrite under -mthread and offsm_domain.reuse)

   Target CLI:
     (1) frama-c -no-unicode -eva \
           -eva-domains cvalue,symbolic-locations,multidim,verified-bitwise \
           -eva-warn-key experimental=inactive \
           bitwise_mthread_and_multidim_hash.c
     (2) frama-c -no-unicode -eva -mthread -mt-interrupt-handlers isr_pack \
           -eva-domains cvalue,bitwise \
           -eva-warn-key experimental=inactive -machdep x86_64 \
           bitwise_mthread_and_multidim_hash.c
*/

#include <stdint.h>

volatile int nondet_hw;

struct packed_halves {
  unsigned short lo;
  unsigned short hi;
};

union packed_word {
  struct packed_halves h;
  unsigned int raw;
};

unsigned int shared_word = 0u;
int g_anchor = 42;

struct ptr_and_tag {
  int *ptr;
  unsigned char tag[4];
};

union ptr_word {
  struct ptr_and_tag pt;
  unsigned long long bits;
};

unsigned long long shared_tagged = 0ULL;

static unsigned int pack_and_store(int a, int b) {
  union packed_word u;
  u.h.lo = (unsigned short)(a & 0xff);
  u.h.hi = (unsigned short)(b & 0xff);
  shared_word = u.raw;
  return (u.raw >> 1) ^ (u.raw & 0xffu);
}

void isr_pack(void) {
  union packed_word u;
  u.h.lo = (unsigned short)(nondet_hw & 0xff);
  u.h.hi = (unsigned short)((nondet_hw >> 8) & 0xff);
  shared_word = u.raw;

  union ptr_word pw;
  pw.bits = 0ULL;
  pw.pt.ptr = &g_anchor;
  pw.pt.tag[0] = (unsigned char)(nondet_hw & 0x7);
  shared_tagged = pw.bits;
}

int main(void) {
  union packed_word arr[4];
  int sum = 0;

  for (int i = 0; i < 4; i++) {
    arr[i].h.lo = (unsigned short)(i + (nondet_hw & 0x0f));
    arr[i].h.hi = (unsigned short)(i * 2 + 1);
    sum += (int)(arr[i].raw & 0xffffu);
  }

  int *p_sum = &sum;
  unsigned int r1 = pack_and_store(nondet_hw & 0x3f, 7);
  unsigned int r2 = pack_and_store(nondet_hw & 0x3f, 7);
  *p_sum += (int)((r1 ^ r2) & 0xffu);

  return sum + (int)(shared_word & 0xffu) + (int)(shared_tagged & 0xffULL);
}
