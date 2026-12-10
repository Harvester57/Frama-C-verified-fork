int a[2];

/*@ requires \subset(&a[0..1], \union(&a[0], &a[1]));
  @ ensures F: \false;
  @*/
void f_subset_union(void) {}
