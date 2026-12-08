/* Control: valid WP float arithmetic, valid u64 switch, and valid membytes frame. */
char t[4];

/*@ terminates \true;
    exits \false;
    assigns t[2..3]; */
void g(void);

/*@ ensures \result == 3.0f; */
float ctl_add(void) {
  return 1.0f + 2.0f;
}

/*@ ensures \result == 1 || \result == 2; */
int ctl_switch(unsigned long long u) {
  switch (u) {
  case 1ULL: return 1;
  default: return 2;
  }
}

void ctl_membytes_frame(void) {
  t[0] = 5;
  g();
  /*@ assert F: t[0] == 5; */
}
