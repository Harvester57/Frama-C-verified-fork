/* Issue #180 (defect): __attribute__((public)) on a formal parameter and
 * __attribute__((private)) on a return type alongside a valid declspec
 * predicate both crash Translate_lightweight with Assert_failure on native
 * Frama-C.
 *
 * With kernel_180_fix.patch applied, parsing and -eva -eva-secure-flow succeed,
 * public formal parameters receive non-interference checks, and valid
 * lightweight declspec predicates are still translated into requires clauses.
 */
#define __fc_private __attribute__((private))
#define __fc_public  __attribute__((public))

//@ axiomatic ValidDeclspec { predicate non_null_ptr(char *s); }

extern int __fc_private secret;

int __fc_private forward_with_declspec(char *__declspec(non_null_ptr) p,
                                       int __fc_public pub_arg) {
  /*@ check security_status(pub_arg) == public; */
  pub_arg = secret;
  return (p != 0);
}

int main(void) {
  char buf = 'a';
  return forward_with_declspec(&buf, 1);
}
