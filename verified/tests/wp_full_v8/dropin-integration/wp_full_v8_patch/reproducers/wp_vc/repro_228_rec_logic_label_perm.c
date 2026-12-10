int x;
/*@ logic integer swp{L1,L2}(integer n) =
      n <= 0 ? \at(x,L1) : swp{L2,L1}(n-1);
*/
/*@ requires x == 1;
    assigns x;
    ensures swp{Pre,Post}(1) == 2;
*/
void f(void) { x = 2; }