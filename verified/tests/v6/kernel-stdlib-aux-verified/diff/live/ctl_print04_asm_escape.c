void def_blob(void) {
  __asm__ (".ascii \"\x07\x09\"\n");
}

int main(void) {
  def_blob();
  return 0;
}
