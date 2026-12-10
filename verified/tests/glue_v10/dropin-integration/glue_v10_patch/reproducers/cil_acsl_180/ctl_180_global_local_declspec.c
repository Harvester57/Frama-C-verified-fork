/* Issue #180 (control): global and local __attribute__((private))/((public))
 * variables plus a valid lightweight __declspec(p) predicate on a formal
 * parameter must work identically before and after kernel_180_fix.patch.
 */
#define __fc_private __attribute__((private))
#define __fc_public  __attribute__((public))

//@ axiomatic CtlDeclspec { predicate my_ok(int *q); }

extern int __fc_private g_secret;
int __fc_public g_pub;

/*@ requires \valid(p); */
void check_declspec(int *__declspec(my_ok) p) {
  /*@ assert my_ok(p); */
  int __fc_public local_pub = 0;
  local_pub = 1;
  /*@ check security_status(local_pub) == public; */
  /*@ check security_status(g_secret) == private; */
  g_pub = local_pub + *p;
}

int main(void) {
  int v = 3;
  check_declspec(&v);
  return g_pub;
}
