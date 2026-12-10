struct U{int *p; int *q;}; int x, y;
int main(void){ struct U u; u.p=&x; u.q=&y; int *r=u.q; return r==&y; }
