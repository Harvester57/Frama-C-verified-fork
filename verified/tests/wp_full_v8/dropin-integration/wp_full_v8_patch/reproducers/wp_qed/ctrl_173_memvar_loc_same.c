int a[4];
/*@ ensures &a[0] < &a[2]; */
void f(void) { a[0] = 1; }
