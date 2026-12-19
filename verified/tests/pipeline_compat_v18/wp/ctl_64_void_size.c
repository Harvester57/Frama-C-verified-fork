/* Control #64: void* buffers have byte-granular block_length, shift,
   and pointer difference. */
char buf[8];

void bl_true(void) {
  void *p = buf;
  //@ check bl_8: \block_length(p) == 8;
}

void shift_true(void) {
  void *p = buf;
  //@ check sh_4: (char *)(p + 4) == buf + 4;
}

void diff_true(void) {
  void *p = buf;
  void *q = buf + 4;
  //@ check diff_4: q - p == 4;
}
