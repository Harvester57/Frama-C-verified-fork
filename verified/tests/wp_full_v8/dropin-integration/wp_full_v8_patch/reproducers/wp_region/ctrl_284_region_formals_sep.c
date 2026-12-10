/*@ requires \valid(p) && \valid(q) && \separated(p, q); assigns *p, *q; */
void f(int *p,int *q){ *p=1; *q=2;
  //@ assert A: *p==1;
}
