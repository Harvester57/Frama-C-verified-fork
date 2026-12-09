/*@ assigns \nothing;
    ensures \result == \max(a,b) && \result >= (real)a && \result >= (real)b; */
int mx(int a, int b) { return a > b ? a : b; }
