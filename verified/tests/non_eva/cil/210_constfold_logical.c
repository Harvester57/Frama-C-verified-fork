/* Issue #210: Cil.constFoldBinOp folds nonzero && e and 0 || e directly to e
 * without normalizing to 0/1 under -keep-logical-operators -constfold. */
int main(void) {
  int y = 9;
  int a = ((y * 0 + 5) && 7) & 3;
  int b = (y * 0 || 80) * 1;
  int c = ((y & 0) + 2 && 4) == 1;
  /*@ assert a == 1 && b == 1 && c == 1; */
  return a + b + c;
}
