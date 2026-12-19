/* Bug #19: cfgWP.probe_vc drops vc.vars when a probe annotation (or
   -wp-counter-examples) is present, discarding passive frame equalities. */
typedef struct {
  const void *ptr;
  unsigned long len;
  int err;
} buf;

/*@ requires \valid(p);
    assigns p->len, p->err;
    ensures keep_ptr: p->ptr == \old(p->ptr);
    ensures reset: p->len == 0 && p->err == 0;
*/
void buf_reset(buf *p)
{
  //@ probe P: p;
  p->len = 0;
  p->err = 0;
}
