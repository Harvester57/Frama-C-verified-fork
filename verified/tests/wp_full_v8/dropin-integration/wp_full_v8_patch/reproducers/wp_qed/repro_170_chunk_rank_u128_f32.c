/* Reproducer: wp/MemTyped.ml Chunk.rank maps UInt128 and M_f32 to rank 9,
 * colliding them into one Why3 map and causing Type mismatch (Float32.t vs int). */
/*@ requires \valid(p) && \valid(q) && \separated(p, q);
    requires *p == 1 && *q == 2.0f;
    ensures *p == 1 && *q == 2.0f;
*/
void f(unsigned __int128 *p, float *q, unsigned __int128 *r) {
    if (r != p && r != q) *r = 3;
}
