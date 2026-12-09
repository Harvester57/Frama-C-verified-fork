/*@ axiomatic A { predicate P(integer a); predicate Q(integer a); } */
/*@ lemma N: \forall integer c; (\forall integer i; (c > 0 ? P(i) : Q(i))) ==> (P(5) || Q(5)); */
