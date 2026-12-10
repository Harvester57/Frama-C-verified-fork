/*@ requires \valid(p + (0..9)); ensures \object_pointer(p + (0..10)); */
void f(int *p) { *p = 1; }
