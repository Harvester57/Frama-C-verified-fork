/*@ requires x == 1.0f; ensures \result == 1; */
int f(float x) { if (x != 0.0f) return 1; return 0; }
