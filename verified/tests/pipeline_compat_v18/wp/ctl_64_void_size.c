/* Control #64: char* buffers have byte-granular block_length, shift,
   and pointer difference on both stock and v18 Frama-C. */
char buf[8];

void bl_true(void) {
  char *p = buf;
  //@ check bl_8: \block_length(p) == 8;
}

void shift_true(void) {
  char *p = buf;
  //@ check sh_4: (p + 4) == buf + 4;
}

void diff_true(void) {
  char *p = buf;
  char *q = buf + 4;
  //@ check diff_4: q - p == 4;
}
