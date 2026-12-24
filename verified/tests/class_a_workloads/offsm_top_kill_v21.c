extern int ext_arr[16];
volatile int vn;

/*@ assigns ext_arr[0..n]; */
void wipe_ext(int n);

volatile unsigned int vu;

int main(void) {
  unsigned int keep = (vu & 0xFFu) | 0x0F00u;
  unsigned int drop = (vu & 0xFFu) | 0x0A00u;
  ext_arr[0] = (int)drop;
  wipe_ext(vn);
  /*@ assert (keep & 0x0F00u) == 0x0F00u; */
  return (int)(keep & 0xFF00u) + ext_arr[0];
}
