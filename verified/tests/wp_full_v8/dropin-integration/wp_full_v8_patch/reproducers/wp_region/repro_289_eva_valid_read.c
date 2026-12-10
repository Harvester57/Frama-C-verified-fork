volatile int v = 1; char c;
int main(void){ char *p = v ? (char*)0 : &c;
  //@ assert A: \valid_read(p);
  return 0;}
