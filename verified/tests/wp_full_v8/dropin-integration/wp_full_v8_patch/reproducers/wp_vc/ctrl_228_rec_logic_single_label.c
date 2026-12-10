int x;
/*@ logic integer keep{L}(integer n) = n <= 0 ? \at(x,L) : keep{L}(n-1); */
/*@ requires x == 1; assigns x; ensures keep{Post}(1) == 2; */
void f(void) { x = 2; }
