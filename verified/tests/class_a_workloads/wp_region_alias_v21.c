#include <stdint.h>

struct S1 {
  int a;
  int b;
};

struct S2 {
  int x;
  int y;
};

extern void ext_cb(void);

/*@ requires \valid((char *)p);
    requires \valid_function(cb);
    assigns \nothing;
    ensures &ext_cb != (void (*)(void))0; */
int f_void_fun(void *p, void (*cb)(void)) {
  (void)cb;
  return (int)(*(char *)p);
}

/*@ requires \valid(p);
    assigns \nothing;
    ensures \result == p->a; */
int f_layout_cast(struct S1 *p) {
  struct S2 *q = (struct S2 *)p;
  return q->x;
}

/*@ assigns *p;
    behavior b_pos:
      assumes x > 0;
      assigns *p;
    behavior b_neg:
      assumes x <= 0;
      assigns \nothing;
    complete behaviors b_pos, b_neg;
    disjoint behaviors b_pos, b_neg; */
extern void ext_write(int *p, int x);

/*@ requires \valid(p) && \valid(q) && \separated(p, q);
    assigns *p;
    ensures *q == \old(*q); */
void f_frame_test(int *p, int *q, int x) {
  ext_write(p, x);
}

/*@ requires \valid(s);
    assigns *s;
    ensures s->a == 1; */
void f_region_test(struct S1 *s) {
  s->a = 1;
  s->b = 2;
}

void set_alias_ptr(int **dst, int *src) {
  *dst = src;
}

int main_alias(void) {
  int v = 42;
  int *p = 0;
  set_alias_ptr(&p, &v);
  int mv = *(int *)(uintptr_t)0x1000u;
  return *p + mv;
}
