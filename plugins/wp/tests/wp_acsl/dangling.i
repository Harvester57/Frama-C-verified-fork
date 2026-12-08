int main(void){
  int *p1, *p2 ;

  int v = 1;
  int* p3 = &v;

  {
    int l ;
    p1 = &l ;
    p2 = &l ;
    //@ assert !\dangling(&p1);
    //@ assert !\dangling(&p2);
  }

  //@ assert \dangling(&p1);
  //@ assert \dangling({ &p1, &p2 });


  //@ assert !\dangling(&p3);
  //@ assert !\dangling({ &p1, &p3 });

  // Note: ACSL uses lifetime definition:
  //@ assert \dangling{Pre}({ &p1, &p2, &p3 });

  int x ;

  //@ check \dangling(&x); // fails and degenerates
  //@ check sanity_check: ko: \false;
}

void non_base(void){
  int *p1b, *p1e, *p2b, *p2e;

  int array1[4];
  p1e = &array1[4];

  {
    int array2[4];
    p2e = &array2[4];
  }

  //@ assert \dangling(&p2e);
  //@ assert !\dangling(&p1e);

  int* p[3];
  {
    int x ;
    p[0] = &x;
    p[1] = &x;
  }

  int l ;
  p[2] = &l;

  //@ assert \dangling(&p[0..1]);
  //@ assert !\dangling(&p[0..2]);
}
