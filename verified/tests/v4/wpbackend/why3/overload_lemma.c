/*@ axiomatic A { logic integer f(integer x) = x;
                  logic integer f(real x) = 0; } */
/*@ axiomatic B { logic integer f_1_(integer x) = x + 1; } */
/*@ lemma L1: f(3) == f_1_(3); */
