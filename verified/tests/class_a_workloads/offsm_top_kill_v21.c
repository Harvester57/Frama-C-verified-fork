extern int ext_arr[4];
extern char ext_byte;

/*@ assigns \union(ext_arr[0], ext_byte) \from \nothing; */
void wipe_ext(void);

volatile unsigned int vu;

int main(void) {
  unsigned int keep = vu | 0x0F00u;
  unsigned int drop = vu | 0x0A00u;
  ext_arr[0] = (int)drop;
  ext_byte = (char)(drop & 0xFFu);
  wipe_ext();
  unsigned int check_bits = keep & 0x0F00u;
  /*@ assert (keep & 0x0F00u) == 0x0F00u; */
  return (int)(check_bits == 0x0F00u) + (int)(ext_arr[0] == 0) + (int)ext_byte;
}
