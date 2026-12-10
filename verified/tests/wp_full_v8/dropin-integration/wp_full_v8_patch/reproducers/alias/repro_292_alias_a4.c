#include <stdint.h>
int main(void){ uintptr_t a=0x1000; *(int*)0x2000=1; *(int*)(a+4)=1; return 0; }
