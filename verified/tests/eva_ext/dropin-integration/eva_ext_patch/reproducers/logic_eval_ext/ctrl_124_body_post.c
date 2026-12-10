int g;
/*@ assigns g;
    ensures g == \old(g) + 1; */
void f(void) { g++; }
int main(void) { g = 0; f(); return g; }
