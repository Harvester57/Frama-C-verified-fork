/*@ assigns \result \from a;
    behavior always:
      assumes a == 0;
      ensures \result == 1; */
int f(int a) { return a + 1; }
int main(void) { return f(0); }
