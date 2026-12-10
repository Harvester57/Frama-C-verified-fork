typedef void (*gen)(void);
void a(int *p){}
void b(int *p,int *q){}
int main(void){ int x; void (*f1)(int*)=a; void (*f2)(int*,int*)=b; gen g; g=(gen)f1; g=(gen)f2; f1(&x); return 0; }
