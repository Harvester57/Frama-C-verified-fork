/*@ axiomatic A { logic integer f(integer x) = x;
                  logic integer f(real x) = 0; } */
/*@ axiomatic B { logic integer h(integer x) = x + 1; } */
/*@ assigns \nothing;
    ensures \result == f(3) && \result == h(3); */
int g(void) { return 4; }
