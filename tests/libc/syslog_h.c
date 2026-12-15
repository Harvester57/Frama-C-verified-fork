/* run.config
   STDOPT:
   STDOPT: #"-no-variadic-translation"
*/
#include <syslog.h>

volatile int nondet;

int main(void) {
  char ok[3] = {'a', 'b', '\0'};
  syslog(LOG_INFO, "%s %.2s", ok, ok);
  if (nondet) {
    char bad[2] = {'a', 'b'};
    syslog(LOG_ERR, "%s", bad); // invalid: not NUL-terminated
    //@ assert unreachable_with_generated_variadic_spec: \false;
  }
  if (nondet) {
    char short_buf[2] = {'a', 'b'};
    syslog(LOG_ERR, "%.5s", short_buf); // invalid: shorter than 5 bytes
    //@ assert unreachable_with_generated_variadic_spec_2: \false;
  }
  return 0;
}
