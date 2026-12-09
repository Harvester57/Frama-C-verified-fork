/*@ axiomatic A { predicate P(integer a); predicate Q(integer a); } */
/*@ lemma N2: (\forall integer i; (i > 0 ? P(i) : Q(i))) ==> P(5); */
