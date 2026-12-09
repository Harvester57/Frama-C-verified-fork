int main(int s) {
  int secret;
TARGET:
  secret = s & 1;
  int pub = secret + 1;
  return pub;
}
