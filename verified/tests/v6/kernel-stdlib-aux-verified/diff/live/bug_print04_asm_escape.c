void def_blob(void) {
  __asm__ (".ascii \"\x0b\x1b\"\n");
}

int main(void) {
  def_blob();
  return 0;
}
