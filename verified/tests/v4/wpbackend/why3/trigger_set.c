typedef int arr[10];
/*@ axiomatic Ax { predicate p(arr a); } */
/*@ lemma T: \forall arr a, integer i, int v; p((TRIGGER: {a \with [i] = v})); */
/*@ lemma U: \forall integer i, integer j; 0 <= i < 10 ==> 0 <= j <= 10 ==> i*j <= 100; */
