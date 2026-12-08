void var(void){
  int x ;
  int y ;

  //@ assert \pointer_comparable(&x, &x+1);
  //@ assert !\pointer_comparable(&x, &y);
}

void typed(void){
  int x ;
  int y ;
  int* px = &x;
  int* py = &y;

  //@ assert \pointer_comparable(px, px+1);
  //@ assert !\pointer_comparable(px, py);
}

void with_cast(void){
  int x ;
  int y ;

  unsigned long px = (unsigned long) &x;
  unsigned long py = (unsigned long) &y;

  // Will warn and be unknown with typed
  //@ assert \pointer_comparable((void*)px, (void*) py);
}
