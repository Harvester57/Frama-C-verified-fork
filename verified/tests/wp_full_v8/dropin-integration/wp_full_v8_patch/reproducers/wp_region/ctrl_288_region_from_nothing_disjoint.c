int x; int *gp;
/*@ assigns gp \from \nothing; */ void init(void){gp=&x;}
/*@ assigns *gp \from \nothing; */ void set(void){*gp=2;}
int main(void){ int local_y=1; init(); set();
  //@ assert A: local_y==1;
  return 0;}
