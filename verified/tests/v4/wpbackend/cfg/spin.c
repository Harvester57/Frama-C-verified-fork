/*@ terminates \true; */
void spin(void) {
L:
  goto L;
}
int main(void) { spin(); return 0; }
