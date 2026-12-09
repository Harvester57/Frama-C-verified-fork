int main(void) {
  const char *s = "\x100";
  return (int)(unsigned char)s[0];
}
