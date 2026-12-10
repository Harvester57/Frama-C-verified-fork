int a[2];

/*@ requires \subset(&a[0..1], &a[0..1]);
  @ ensures F: \false;
  @*/
void f_subset_union_ctl(void) {}
