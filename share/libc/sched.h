/**************************************************************************/
/*                                                                        */
/*  SPDX-License-Identifier LGPL-2.1                                      */
/*  Copyright (C)                                                         */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  */
/*                                                                        */
/**************************************************************************/

#ifndef __FC_SCHED_H
#define __FC_SCHED_H
#include "features.h"
__PUSH_FC_STDLIB

#include "__fc_define_timespec.h"
#include "__fc_define_pid_t.h"
#include "__fc_define_size_t.h"
#include <errno.h>

__BEGIN_DECLS

struct sched_param {
  int sched_priority;
};

#define SCHED_OTHER             0
#define SCHED_FIFO              1
#define SCHED_RR                2
#define SCHED_SPORADIC          6

/*@
  assigns \result \from policy;
  assigns errno \from indirect:policy;
*/
extern int sched_get_priority_max(int policy);

/*@
  assigns \result \from policy;
  assigns errno \from indirect:policy;
*/
extern int sched_get_priority_min(int policy);

/*@
  assigns \result, *param \from pid; //missing: \from 'process parameters';
  assigns errno \from indirect:pid; //missing: \from 'process parameters';
*/
extern int sched_getparam(pid_t pid, struct sched_param *param);

/*@
  assigns \result \from pid; //missing: \from 'process parameters';
  assigns errno \from indirect:pid; //missing: \from 'process parameters';
*/
extern int sched_getscheduler(pid_t pid);

/*@
  assigns \result, *interval \from indirect:pid;
    //missing: \from 'process parameters';
  assigns errno \from indirect:pid; //missing: \from 'pid table';
*/
extern int sched_rr_get_interval(pid_t pid, struct timespec *interval);

/*@
  assigns \result \from pid, *param; //missing: assigns 'process parameters';
  assigns errno \from indirect:pid; //missing: \from 'process parameters';
*/
extern int sched_setparam(pid_t pid, const struct sched_param *param);

/*@
  assigns \result \from indirect:pid, indirect:policy, indirect:*param;
    //missing: assigns 'process parameters',
    //         and '\from previous scheduling policy';
  assigns errno \from indirect:pid, indirect:policy, indirect:*param;
    //missing: from 'process parameters';
*/
extern int sched_setscheduler(pid_t pid, int policy,
                              const struct sched_param *param);

/*@
  assigns \result \from \nothing; //missing: \from 'thread status'
*/
extern int sched_yield(void);


// Non-POSIX; GNU extensions (glibc <sched.h> / <bits/cpu-set.h>)

#define __CPU_SETSIZE 1024
#define __NCPUBITS (8 * sizeof(__cpu_mask))

typedef unsigned long int __cpu_mask;

#define __CPUELT(cpu) ((cpu) / __NCPUBITS)
#define __CPUMASK(cpu) ((__cpu_mask)1 << ((cpu) % __NCPUBITS))
#define __FC_CPU_WORD(cpusetp, cpu) ((&(cpusetp)->__bits[0])[__CPUELT(cpu)])

typedef struct __fc_cpu_set_t {
  __cpu_mask __bits[__CPU_SETSIZE / __NCPUBITS];
} cpu_set_t;

#define CPU_SETSIZE __CPU_SETSIZE

#if __FC_ULONG_MAX == 18446744073709551615ULL
#define __FC_CPU_ZERO_INIT {{0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0}}
#elif __FC_ULONG_MAX == 4294967295ULL
#define __FC_CPU_ZERO_INIT                                                     \
  {{0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,                            \
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0}}
#else
#define __FC_CPU_ZERO_INIT {{0}}
#endif

/*@
  requires whole_words: setsize % sizeof(__cpu_mask) == 0;
  requires valid_set:
    \valid(setp->__bits + (0 .. setsize / sizeof(__cpu_mask) - 1));
  assigns setp->__bits[0 .. setsize / sizeof(__cpu_mask) - 1] \from \nothing;
  ensures zeroed:
    \forall integer k; 0 <= k < setsize / sizeof(__cpu_mask) ==>
      setp->__bits[k] == 0;
  ensures zeroed_values:
    \subset(setp->__bits[0 .. setsize / sizeof(__cpu_mask) - 1], {0});
  ensures initialization:set:
    \initialized(setp->__bits + (0 .. setsize / sizeof(__cpu_mask) - 1));
*/
__FC_EXTERN_FOR_MACRO(CPU_ZERO_S)
void __fc_cpu_zero_s(size_t setsize, cpu_set_t *setp);

/*@
  requires valid_set:
    \valid_read(setp->__bits + (0 .. setsize / sizeof(__cpu_mask) - 1));
  requires initialization:set:
    \initialized(setp->__bits + (0 .. setsize / sizeof(__cpu_mask) - 1));
  assigns \result
    \from setp->__bits[0 .. setsize / sizeof(__cpu_mask) - 1],
          indirect:setsize;
  ensures count_range: 0 <= \result <= 8 * setsize;
*/
extern int __sched_cpucount(size_t setsize, const cpu_set_t *setp);

#define __CPU_ZERO_S(setsize, cpusetp)                                         \
  do {                                                                         \
    size_t __fc_setsize = (setsize);                                           \
    cpu_set_t *__fc_cpusetp = (cpusetp);                                       \
    if (__fc_setsize == sizeof(cpu_set_t))                                     \
      CPU_ZERO(__fc_cpusetp);                                                  \
    else                                                                       \
      __fc_cpu_zero_s(__fc_setsize, __fc_cpusetp);                             \
  } while (0)

#define __CPU_SET_S(cpu, setsize, cpusetp)                                     \
  (__extension__({                                                             \
    size_t __fc_cpu = (cpu);                                                   \
    __fc_cpu / 8 < (setsize)                                                   \
      ? (__FC_CPU_WORD(cpusetp, __fc_cpu) |= __CPUMASK(__fc_cpu))              \
      : 0;                                                                     \
  }))

#define __CPU_CLR_S(cpu, setsize, cpusetp)                                     \
  (__extension__({                                                             \
    size_t __fc_cpu = (cpu);                                                   \
    __fc_cpu / 8 < (setsize)                                                   \
      ? (__FC_CPU_WORD(cpusetp, __fc_cpu) &= ~__CPUMASK(__fc_cpu))             \
      : 0;                                                                     \
  }))

#define __CPU_ISSET_S(cpu, setsize, cpusetp)                                   \
  (__extension__({                                                             \
    size_t __fc_cpu = (cpu);                                                   \
    __fc_cpu / 8 < (setsize)                                                   \
      ? (__FC_CPU_WORD(cpusetp, __fc_cpu) & __CPUMASK(__fc_cpu)) != 0          \
      : 0;                                                                     \
  }))

#define __CPU_COUNT_S(setsize, cpusetp) __sched_cpucount(setsize, cpusetp)

#define __CPU_EQUAL_S(setsize, cpusetp1, cpusetp2)                             \
  (__extension__({                                                             \
    const __cpu_mask *__fc_arr1 = &(cpusetp1)->__bits[0];                      \
    const __cpu_mask *__fc_arr2 = &(cpusetp2)->__bits[0];                      \
    size_t __fc_imax = (setsize) / sizeof(__cpu_mask);                         \
    size_t __fc_i;                                                             \
    for (__fc_i = 0; __fc_i < __fc_imax; ++__fc_i)                             \
      if (__fc_arr1[__fc_i] != __fc_arr2[__fc_i])                              \
        break;                                                                 \
    __fc_i == __fc_imax;                                                       \
  }))

#define __CPU_OP_S(setsize, destset, srcset1, srcset2, op)                     \
  (__extension__({                                                             \
    cpu_set_t *__fc_dest = (destset);                                          \
    const __cpu_mask *__fc_arr1 = &(srcset1)->__bits[0];                       \
    const __cpu_mask *__fc_arr2 = &(srcset2)->__bits[0];                       \
    size_t __fc_imax = (setsize) / sizeof(__cpu_mask);                         \
    size_t __fc_i;                                                             \
    for (__fc_i = 0; __fc_i < __fc_imax; ++__fc_i)                             \
      (&__fc_dest->__bits[0])[__fc_i] = __fc_arr1[__fc_i] op __fc_arr2[__fc_i];\
    __fc_dest;                                                                 \
  }))

#define __CPU_ALLOC_SIZE(count)                                                \
  ((((count) + __NCPUBITS - 1) / __NCPUBITS) * sizeof(__cpu_mask))

#define CPU_ZERO(cpusetp)                                                      \
  do {                                                                         \
    *(cpusetp) = (cpu_set_t)__FC_CPU_ZERO_INIT;                                \
  } while (0)
#define CPU_SET(cpu, cpusetp) __CPU_SET_S(cpu, sizeof(cpu_set_t), cpusetp)
#define CPU_CLR(cpu, cpusetp) __CPU_CLR_S(cpu, sizeof(cpu_set_t), cpusetp)
#define CPU_ISSET(cpu, cpusetp) __CPU_ISSET_S(cpu, sizeof(cpu_set_t), cpusetp)
#define CPU_COUNT(cpusetp) __CPU_COUNT_S(sizeof(cpu_set_t), cpusetp)

#define CPU_ZERO_S(setsize, cpusetp) __CPU_ZERO_S(setsize, cpusetp)
#define CPU_SET_S(cpu, setsize, cpusetp) __CPU_SET_S(cpu, setsize, cpusetp)
#define CPU_CLR_S(cpu, setsize, cpusetp) __CPU_CLR_S(cpu, setsize, cpusetp)
#define CPU_ISSET_S(cpu, setsize, cpusetp) __CPU_ISSET_S(cpu, setsize, cpusetp)
#define CPU_COUNT_S(setsize, cpusetp) __CPU_COUNT_S(setsize, cpusetp)

#define CPU_EQUAL(cpusetp1, cpusetp2)                                          \
  __CPU_EQUAL_S(sizeof(cpu_set_t), cpusetp1, cpusetp2)
#define CPU_EQUAL_S(setsize, cpusetp1, cpusetp2)                               \
  __CPU_EQUAL_S(setsize, cpusetp1, cpusetp2)

#define CPU_AND(destset, srcset1, srcset2)                                     \
  __CPU_OP_S(sizeof(cpu_set_t), destset, srcset1, srcset2, &)
#define CPU_OR(destset, srcset1, srcset2)                                      \
  __CPU_OP_S(sizeof(cpu_set_t), destset, srcset1, srcset2, |)
#define CPU_XOR(destset, srcset1, srcset2)                                     \
  __CPU_OP_S(sizeof(cpu_set_t), destset, srcset1, srcset2, ^)
#define CPU_AND_S(setsize, destset, srcset1, srcset2)                          \
  __CPU_OP_S(setsize, destset, srcset1, srcset2, &)
#define CPU_OR_S(setsize, destset, srcset1, srcset2)                           \
  __CPU_OP_S(setsize, destset, srcset1, srcset2, |)
#define CPU_XOR_S(setsize, destset, srcset1, srcset2)                          \
  __CPU_OP_S(setsize, destset, srcset1, srcset2, ^)

#define CPU_ALLOC_SIZE(count) __CPU_ALLOC_SIZE(count)

/*@
  //missing: assigns 'process cpu affinity'
  requires valid_mask:
    \valid_read(mask->__bits +
                (0 .. (cpusetsize + sizeof(__cpu_mask) - 1) / sizeof(__cpu_mask) - 1));
  requires initialization:mask:
    \initialized(mask->__bits +
                 (0 .. (cpusetsize + sizeof(__cpu_mask) - 1) / sizeof(__cpu_mask) - 1));
  assigns \result, errno
    \from indirect:pid, indirect:cpusetsize,
          indirect:mask->__bits[0 .. (cpusetsize + sizeof(__cpu_mask) - 1) / sizeof(__cpu_mask) - 1];
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int sched_setaffinity(pid_t pid, size_t cpusetsize,
                             const cpu_set_t *mask);

/*@
  //missing: \from 'process cpu affinity'
  requires valid_mask:
    \valid(mask->__bits + (0 .. cpusetsize / sizeof(__cpu_mask) - 1));
  assigns mask->__bits[0 .. cpusetsize / sizeof(__cpu_mask) - 1]
    \from indirect:pid, indirect:cpusetsize;
  assigns \result, errno \from indirect:pid, indirect:cpusetsize;
  ensures result_ok_or_error: \result == 0 || \result == -1;
  ensures initialization:mask:
    \result == 0 ==>
      \initialized(mask->__bits + (0 .. cpusetsize / sizeof(__cpu_mask) - 1));
*/
extern int sched_getaffinity(pid_t pid, size_t cpusetsize, cpu_set_t *mask);

__END_DECLS
__POP_FC_STDLIB
#endif
