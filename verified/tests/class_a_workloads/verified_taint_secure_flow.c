/* Genuine C99 secure-flow workload exercising verified-taint direct/indirect
   non-interference checks (assign & assume interference) and single-state
   pretty-printing under -eva-secure-flow.

   Target CLI:
     frama-c -no-unicode -eva -eva-secure-flow \
       -eva-domains cvalue,verified-taint \
       -eva-msg-key d-verified-taint \
       -eva-warn-key experimental=inactive \
       verified_taint_secure_flow.c
*/

extern unsigned int user_input;
extern unsigned int __attribute__((private)) secret_key;
extern unsigned int __attribute__((public)) public_digest;

int main(void) {
  unsigned int acc = user_input;
  unsigned int leak = 0u;

  /* Direct assignment non-interference check */
  if (user_input < 100u) {
    public_digest = secret_key ^ 0x5au;
  }

  /* Indirect control-flow assume non-interference check */
  if (secret_key > 16u) {
    leak = 1u;
    public_digest = acc + leak;
    Frama_C_dump_each();
  } else {
    leak = 2u;
    public_digest = acc + leak;
  }

  return (int)(public_digest & 0xffu);
}
