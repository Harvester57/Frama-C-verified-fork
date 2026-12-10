/*@ requires \valid(p) && \valid(q) && \separated(p, q); requires *p == 1 && *q == 2.0f; ensures *p == 1 && *q == 2.0f; */
void f(unsigned long long *p, float *q, unsigned long long *r) { if (r != p && r != q) *r = 3; }
