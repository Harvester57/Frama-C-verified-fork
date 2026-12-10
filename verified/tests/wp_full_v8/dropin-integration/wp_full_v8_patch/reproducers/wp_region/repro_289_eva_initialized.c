volatile int v = 0;
int main(void){ int x; if (v) x=1;
  //@ assert A: \initialized(&x);
  return 0;}
