struct S{int a;int b;} s;
int main(void){ int *q=&s.a; *q=1; s.b=2;
  //@ assert A: *q==1;
  return 0;}
