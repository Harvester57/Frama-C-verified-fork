/* Control #19: with probe present, valid postcondition stays proved while
   genuinely false frame-violating postcondition remains unproved. */
typedef struct {
  const void *ptr;
  unsigned long len;
  int err;
} buf;

/*@ requires \valid(p);
    assigns p->len, p->err;
    ensures bad_ptr: p->ptr != \old(p->ptr);
    ensures reset: p->len == 0 && p->err == 0;
*/
void buf_reset_ctl(buf *p)
{
  //@ probe P: p;
  p->len = 0;
  p->err = 0;
}
