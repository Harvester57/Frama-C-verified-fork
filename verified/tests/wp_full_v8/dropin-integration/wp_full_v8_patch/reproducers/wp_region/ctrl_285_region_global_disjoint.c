int x, y; int *g=&y;
int main(void){ x=0; *g=1;
  //@ assert A: x==0;
  return 0;}
