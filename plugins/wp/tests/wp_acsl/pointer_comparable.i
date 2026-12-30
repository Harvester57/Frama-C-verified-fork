/* run.config*
   STDOPT:
   STDOPT: +"-wp-model bytes -wp-timeout 10"
*/

void var(void){
  int x ;
  int y ;

  //@ assert \pointer_comparable(&x, &x+1);
  //@ assert !\pointer_comparable(&x, &y);
  //@ assert !\pointer_comparable(&x, &x+2);
}

void typed(void){
  int x ;
  int y ;
  int* px = &x;
  int* py = &y;

  //@ assert \pointer_comparable(px, px+1);
  //@ assert !\pointer_comparable(px, py);
  //@ assert !\pointer_comparable(px, px+2);
}

void with_cast(void){ // none of these can be proved with typed
  int x ;
  int y ;

  unsigned long px = (unsigned long) &x;
  unsigned long py = (unsigned long) &y;

  //@ assert \pointer_comparable((void*)px, (void*) px);
  //@ assert !\pointer_comparable((void*)px, (void*) py);

  //@ assert \pointer_comparable((void*)px, ((char*)px)+2);
  //@ assert lack: \pointer_comparable((void*)px, (char*)(px+2)); // for now can't prove t

  //@ assert !\pointer_comparable((void*)px, ((char*)px)+9);
  //@ assert lack: !\pointer_comparable((void*)px, (char*)(px+9)); // for now can't prove t
}
