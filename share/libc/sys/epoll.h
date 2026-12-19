/**************************************************************************/
/*                                                                        */
/*  SPDX-License-Identifier LGPL-2.1                                      */
/*  Copyright (C)                                                         */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  */
/*                                                                        */
/**************************************************************************/

// Non-POSIX; Linux-specific

#ifndef __FC_SYS_EPOLL_H
#define __FC_SYS_EPOLL_H
#include "../features.h"
#include <stdint.h>
__PUSH_FC_STDLIB
__BEGIN_DECLS

#include "../__fc_define_max_open_files.h"
#include "../__fc_define_sigset_t.h"
#include <errno.h>

extern volatile int Frama_C_entropy_source;

// The values used below are based on Linux.
#define EPOLLIN 0x001
#define EPOLLPRI 0x002
#define EPOLLOUT 0x004
#define EPOLLERR 0x008
#define EPOLLHUP 0x010
#define EPOLLRDNORM 0x040
#define EPOLLRDBAND 0x080
#define EPOLLWRNORM 0x100
#define EPOLLWRBAND 0x200
#define EPOLLMSG 0x400
#define EPOLLRDHUP 0x2000
#define EPOLLEXCLUSIVE (1u << 28)
#define EPOLLWAKEUP (1u << 29)
#define EPOLLONESHOT (1u << 30)
#define EPOLLET (1u << 31)

// Same value as O_CLOEXEC
#define EPOLL_CLOEXEC 0x80000

#define EPOLL_CTL_ADD 1
#define EPOLL_CTL_DEL 2
#define EPOLL_CTL_MOD 3

typedef union epoll_data {
  void *ptr;
  int fd;
  uint32_t u32;
  uint64_t u64;
} epoll_data_t;

// On x86_64, Linux packs this structure (12 bytes instead of 16).
struct epoll_event {
  uint32_t events;
  epoll_data_t data;
}
#ifdef __x86_64__
  __attribute__((__packed__))
#endif
  ;

/*@
  requires valid_size: size > 0;
  assigns \result, errno \from indirect:size;
  ensures valid_fd_or_error: \result == -1 || 0 <= \result < __FC_MAX_OPEN_FILES;
*/
extern int epoll_create(int size);

/*@
  assigns \result, errno \from indirect:flags;
  ensures valid_fd_or_error: \result == -1 || 0 <= \result < __FC_MAX_OPEN_FILES;
*/
extern int epoll_create1(int flags);

/*@
  requires valid_epfd: 0 <= epfd < __FC_MAX_OPEN_FILES;
  requires valid_fd: 0 <= fd < __FC_MAX_OPEN_FILES;
  requires valid_op:
    op == EPOLL_CTL_ADD || op == EPOLL_CTL_DEL || op == EPOLL_CTL_MOD;
  requires valid_event: op == EPOLL_CTL_DEL || \valid_read(event);
  //missing: assigns 'interest list of epfd' \from fd, op, event->events, event->data;
  assigns \result, errno \from indirect:epfd, indirect:op, indirect:fd,
                               indirect:event, indirect:event->events,
                               indirect:Frama_C_entropy_source;
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int epoll_ctl(int epfd, int op, int fd, struct epoll_event *event);

/*@
  requires valid_epfd: 0 <= epfd < __FC_MAX_OPEN_FILES;
  requires valid_maxevents: maxevents > 0;
  requires valid_events: \valid(events + (0 .. maxevents - 1));
  assigns \result, errno \from indirect:epfd, indirect:maxevents,
                               indirect:timeout,
                               indirect:Frama_C_entropy_source;
  assigns events[0 .. maxevents - 1]
    \from indirect:epfd, indirect:maxevents, indirect:timeout,
          indirect:Frama_C_entropy_source;
  behavior full:
    assumes nondet_full: Frama_C_entropy_source != 0;
    ensures result_full: \result == maxevents;
    ensures initialization:events: \initialized(events + (0 .. maxevents - 1));
  behavior partial_timeout_or_error:
    assumes nondet_partial: Frama_C_entropy_source == 0;
    ensures error_timeout_or_bounded: -1 <= \result < maxevents;
    ensures initialization:events: \initialized(events + (0 .. \result - 1));
    //note: for \result <= 0, the above range is empty, as intended
  disjoint behaviors;
  complete behaviors;
*/
extern int epoll_wait(int epfd, struct epoll_event *events,
                      int maxevents, int timeout);

/*@
  requires valid_epfd: 0 <= epfd < __FC_MAX_OPEN_FILES;
  requires valid_maxevents: maxevents > 0;
  requires valid_events: \valid(events + (0 .. maxevents - 1));
  requires valid_sigmask_or_null: sigmask == \null || \valid_read(sigmask);
  requires initialization:sigmask: sigmask == \null || \initialized(sigmask);
  assigns \result, errno \from indirect:epfd, indirect:maxevents,
                               indirect:timeout, indirect:sigmask,
                               indirect:*sigmask,
                               indirect:Frama_C_entropy_source;
  assigns events[0 .. maxevents - 1]
    \from indirect:epfd, indirect:maxevents, indirect:timeout,
          indirect:sigmask, indirect:*sigmask,
          indirect:Frama_C_entropy_source;
  behavior full:
    assumes nondet_full: Frama_C_entropy_source != 0;
    ensures result_full: \result == maxevents;
    ensures initialization:events: \initialized(events + (0 .. maxevents - 1));
  behavior partial_timeout_or_error:
    assumes nondet_partial: Frama_C_entropy_source == 0;
    ensures error_timeout_or_bounded: -1 <= \result < maxevents;
    ensures initialization:events: \initialized(events + (0 .. \result - 1));
  disjoint behaviors;
  complete behaviors;
*/
extern int epoll_pwait(int epfd, struct epoll_event *events,
                       int maxevents, int timeout, const sigset_t *sigmask);

__END_DECLS
__POP_FC_STDLIB
#endif
