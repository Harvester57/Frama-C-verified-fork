int g;
/*@ assigns g \from \nothing;
    assigns \result \from g; */
int ext(int x);
int main(int a, int b) {
  g = a;
  return ext(b);
}
