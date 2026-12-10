int x, y, z;
int main(void){ int *a=&y, *b=&z;
  unsigned char *d=(unsigned char*)&b; unsigned char *s=(unsigned char*)&a;
  d[0]=s[0]; x=1; *b=2;
  //@ assert A: x==1;
  return 0;}
