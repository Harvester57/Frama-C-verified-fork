void f(int* p) {
    if (p != 0) {
        *p = 0;
    }

    // ...

    if (p != 0) {
        (*p) ++;
    }
}

int main() {
    volatile int nondet = 0;
    int x;
    int *p = nondet ? 0 : &x;
    f(p);
    return 0;
}
