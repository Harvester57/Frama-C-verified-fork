/*@ axiomatic Ax { logic integer g(integer x); logic integer h(integer x); } */
/*@ lemma T: \forall integer x, integer y; x > 0 ==> g(x) > 0 && (TRIGGER: h(y)) == h(y); */
/*@ lemma U: \forall integer i, integer j; 0 <= i < 10 ==> 0 <= j <= 10 ==> i*j <= 100; */
