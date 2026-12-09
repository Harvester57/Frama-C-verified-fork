typedef unsigned long size_t;
void *calloc(size_t nmemb, size_t size);
void f(void) {
  int *p = calloc(4, 0);
  (void)p;
}
