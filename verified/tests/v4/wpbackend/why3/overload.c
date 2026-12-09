/*@ axiomatic A { logic integer f(integer x) = x;
                  logic integer f(real x) = 0; } */
/*@ axiomatic B { logic integer f_1_(integer x) = x + 1; } */
/*@ assigns \nothing;
    ensures \result == f(3) && \result == f_1_(3); */
int g(void) { return 4; }
