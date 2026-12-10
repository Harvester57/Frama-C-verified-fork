struct I{int *g;}; struct O{int pad; struct I in;} o; int x, y;
int main(void){ o.in.g=&x; int *r=&y; return r==o.in.g; }
