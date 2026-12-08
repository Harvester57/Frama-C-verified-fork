/* Issue #298: Logic_typing.partial_unif binds _A to \list<_A> without an
 * occurs check, causing infinite expansion hang in instantiate. */
/*@ predicate bad2 = \let x = \Nil; x == [| x |]; */
void f(void) {}
