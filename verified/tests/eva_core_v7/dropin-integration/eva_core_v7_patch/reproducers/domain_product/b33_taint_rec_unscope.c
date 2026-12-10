volatile int v;
int secret;
int out;

void rec(int n) {
  int loc = 0;
  if (n > 0) {
    loc = secret;
    rec(n - 1);
    out = loc;
  }
}

int main(void) {
  secret = v;
  /*@ taint secret; */
  rec(1);
  Frama_C_domain_show_each_out(out);
  return 0;
}
