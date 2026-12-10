typedef char __attribute__((fc_mutable)) mchar;
const mchar s[4] = "abc";
int main(void) { return s[0]; }
