/* Bug #64: Ctypes.object_of maps TVoid to int (4 bytes) instead of char
   (1 byte), and MemBytes/MemTyped/MemVar give fixed sizes to functions. */
char buf[8];

void bl_false(void) {
  void *p = buf;
  //@ check bl_32: \block_length(p) == 32;
}

void shift_false(void) {
  void *p = buf;
  //@ check sh_16: (char *)(p + 4) == buf + 16;
}

void diff_false(void) {
  void *p = buf;
  void *q = buf + 4;
  //@ check diff_1: q - p == 1;
}

void dummy_fn(void) {}

/*@ assigns \nothing; */
void blen_fun(void) {
  char *c = (char *)dummy_fn;
  //@ check ko_bl8: \block_length(c) >= 8;
  //@ check ko_bl1: \block_length(c) == 1;
}
