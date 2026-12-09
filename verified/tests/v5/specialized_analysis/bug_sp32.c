int arr[2] = {0, 0};
int main(int s) {
  int secret;
TARGET:
  secret = s & 1;
  arr[secret] = 1;
  int pub = arr[0];
  return pub;
}
