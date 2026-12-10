struct S{int *f;}; int x, y;
int main(void){ struct S s1, s2; s1.f=&x; s2.f=&y; int *r=s2.f; return r==&y; }
