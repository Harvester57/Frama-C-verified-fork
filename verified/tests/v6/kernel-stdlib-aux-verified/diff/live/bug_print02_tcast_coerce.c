/*@ requires a == 3 && b == 2;
    ensures ((real)a) / b == 1.0;
    assigns \nothing;
*/
void unsound_flip(int a, int b) { (void)a; (void)b; }

int main(void) {
  unsound_flip(3, 2);
  return 0;
}
