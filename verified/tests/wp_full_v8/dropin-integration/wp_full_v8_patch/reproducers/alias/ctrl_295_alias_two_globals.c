int g1, g2; int *get1(void){ return &g1; }
int main(void){ int *p=get1(); int *q=&g2; return p==q; }
