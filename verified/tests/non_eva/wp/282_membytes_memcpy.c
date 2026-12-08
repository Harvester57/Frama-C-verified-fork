/* Issue #282: membytes_{le,be}.mlw memcpy passes size as end index instead of
 * psrc.offset + size to to_seq, dropping havoc on t[2..3] under -wp-model bytes+raw. */
char t[4];

/*@ assigns t[2..3]; */
void g(void);

void f(void) {
  t[2] = 5;
  g();
  /*@ assert A: t[2] == 5; */
}
