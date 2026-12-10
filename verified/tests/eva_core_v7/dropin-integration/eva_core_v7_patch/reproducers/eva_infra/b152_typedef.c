typedef void free_fn(void *);
/*@ assigns \nothing; */
free_fn my_free;
int main(void) {
  my_free(0);
  return 0;
}
