int x;

/*@ requires \pointer_comparable(&x, &x);
  @ ensures F: \false;
  @*/
void f_ptr_cmp_ctl(void) {}
