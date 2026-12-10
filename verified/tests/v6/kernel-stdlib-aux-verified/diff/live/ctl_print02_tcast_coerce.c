/*@ requires a == 3 && b == 2;
    ensures ((real)a) / 2.0 == 1.5;
    assigns \nothing;
*/
void ctrl_ok(int a, int b) { (void)a; (void)b; }

int main(void) {
  ctrl_ok(3, 2);
  return 0;
}
