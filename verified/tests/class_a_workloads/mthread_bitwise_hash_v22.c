/* Genuine C99 pthread concurrency workload exercising Verified_Offsm.hash
   (BitwiseOffsm_core):
     - bw_hash_offsm_or_top

   Under -mthread with -eva-domains cvalue,verified-bitwise and -eva-slevel 8,
   repeated calls to helper() and branch state-set merges hash the Eva domain
   product state via Memexec (Domain.Hashtbl) and State_set, invoking
   Mt_domain.State.hash -> Value.hash -> Value_product.hash ->
   Verified_Offsm.hash -> Bitwise_offsm_rocq.bw_hash_offsm_or_top.

   Target CLI:
     frama-c -no-unicode -mthread -mt-threads-lib pthreads \
       -eva-domains cvalue,verified-bitwise -eva-slevel 8 -eva \
       mthread_bitwise_hash.c
*/

#include <pthread.h>

volatile unsigned int nondet;
unsigned int shared = 0;
pthread_mutex_t mtx;

unsigned int helper(unsigned int v) {
  unsigned int hi = v & 0x80000000U;
  unsigned int lo = v & 0x000000ffU;
  if (nondet & 1U) {
    return hi | lo;
  }
  return hi | (lo ^ 0x0fU);
}

void *worker(void *arg) {
  pthread_mutex_lock(&mtx);
  shared = helper(nondet);
  pthread_mutex_unlock(&mtx);
  return arg;
}

int main(void) {
  pthread_t t;
  pthread_mutex_init(&mtx, 0);
  pthread_create(&t, 0, worker, 0);
  unsigned int a = helper(nondet);
  unsigned int b = helper(nondet);
  pthread_mutex_lock(&mtx);
  unsigned int r = (shared ^ a ^ b) & 0x800000ffU;
  pthread_mutex_unlock(&mtx);
  pthread_join(t, 0);
  return (int)r;
}
