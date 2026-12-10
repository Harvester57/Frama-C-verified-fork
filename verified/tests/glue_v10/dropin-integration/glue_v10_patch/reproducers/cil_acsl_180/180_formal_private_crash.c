/* Issue #180 (defect): __attribute__((private)) on a formal parameter crashes
 * Translate_lightweight.annotateFunFromDeclspec.annotate_var with
 * Assert_failure because Eva's taint domain registers 0-ary logic constant
 * "private" (l_profile = [], l_type = Some int) in Logic_env.
 *
 * With kernel_180_fix.patch applied, parsing succeeds and -eva -eva-secure-flow
 * taints the private formal parameter and reports a direct non-interference
 * violation when assigning it to a public variable.
 */
#define __fc_private __attribute__((private))
#define __fc_public  __attribute__((public))

int __fc_public sink;

int helper(int __fc_private secret_param) {
  sink = secret_param;
  return 0;
}

int main(int __fc_private secret_arg) {
  /*@ check security_status(secret_arg) == private; */
  return helper(secret_arg);
}
