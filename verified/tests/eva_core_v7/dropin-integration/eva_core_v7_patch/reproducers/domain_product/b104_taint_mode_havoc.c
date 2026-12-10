volatile int nd;
int secret, pub, out;
void copy(void) { pub = secret; }
int main(void) {
  secret = nd ? 7 : 8;
  /*@ taint secret; */
  copy();
  out = pub;
  /*@ check not_tainted: !\tainted(out); */
  return out;
}
