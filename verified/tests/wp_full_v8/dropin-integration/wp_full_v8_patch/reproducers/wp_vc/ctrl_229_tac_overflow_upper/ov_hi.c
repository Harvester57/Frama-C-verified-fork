/*@ requires 128 <= x <= 200;
    ensures \result == x - 256; */
signed char f(int x) { return (signed char)x; }
