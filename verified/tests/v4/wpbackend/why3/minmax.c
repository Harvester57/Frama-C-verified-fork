/*@ assigns \nothing;
    ensures \result == \max(a,b) && \result == \max((real)a,(real)b); */
int mx(int a, int b) { return a > b ? a : b; }
