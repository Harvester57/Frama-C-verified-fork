void A(int n);
void B(int n);
void C(int n);

void A(int n) { if (n > 0) B(n - 1); }
void B(int n) { if (n > 0) C(n - 1); }
void C(int n) { if (n > 0) A(n - 1); }
void R1(int n) { A(n); C(n); }
void R2(int n) { B(n); }

int main(void) {
  R1(1);
  R2(1);
  return 0;
}
