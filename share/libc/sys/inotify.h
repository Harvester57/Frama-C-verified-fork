/**************************************************************************/
/*                                                                        */
/*  SPDX-License-Identifier LGPL-2.1                                      */
/*  Copyright (C)                                                         */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  */
/*                                                                        */
/**************************************************************************/

// Non-POSIX; Linux-specific

#ifndef __FC_SYS_INOTIFY_H
#define __FC_SYS_INOTIFY_H
#include "../features.h"
#include <stdint.h>
__PUSH_FC_STDLIB
__BEGIN_DECLS

#include "../__fc_define_max_open_files.h"
#include "../__fc_string_axiomatic.h"
#include <errno.h>

struct inotify_event {
  int wd;
  uint32_t mask;
  uint32_t cookie;
  uint32_t len; // size of name, including the terminating null bytes
  char name[];
};

// The values used below are based on Linux.
#define IN_ACCESS 0x00000001
#define IN_MODIFY 0x00000002
#define IN_ATTRIB 0x00000004
#define IN_CLOSE_WRITE 0x00000008
#define IN_CLOSE_NOWRITE 0x00000010
#define IN_CLOSE (IN_CLOSE_WRITE | IN_CLOSE_NOWRITE)
#define IN_OPEN 0x00000020
#define IN_MOVED_FROM 0x00000040
#define IN_MOVED_TO 0x00000080
#define IN_MOVE (IN_MOVED_FROM | IN_MOVED_TO)
#define IN_CREATE 0x00000100
#define IN_DELETE 0x00000200
#define IN_DELETE_SELF 0x00000400
#define IN_MOVE_SELF 0x00000800
#define IN_UNMOUNT 0x00002000
#define IN_Q_OVERFLOW 0x00004000
#define IN_IGNORED 0x00008000
#define IN_ONLYDIR 0x01000000
#define IN_DONT_FOLLOW 0x02000000
#define IN_EXCL_UNLINK 0x04000000
#define IN_MASK_CREATE 0x10000000
#define IN_MASK_ADD 0x20000000
#define IN_ISDIR 0x40000000
#define IN_ONESHOT 0x80000000
#define IN_ALL_EVENTS                                                    \
  (IN_ACCESS | IN_MODIFY | IN_ATTRIB | IN_CLOSE_WRITE | IN_CLOSE_NOWRITE \
   | IN_OPEN | IN_MOVED_FROM | IN_MOVED_TO | IN_CREATE | IN_DELETE       \
   | IN_DELETE_SELF | IN_MOVE_SELF)

// Flags for inotify_init1; same values as O_CLOEXEC and O_NONBLOCK
#define IN_CLOEXEC 0x80000
#define IN_NONBLOCK 0x800

/*@
  assigns \result, errno \from \nothing;
  ensures valid_fd_or_error: \result == -1 || 0 <= \result < __FC_MAX_OPEN_FILES;
*/
extern int inotify_init(void);

/*@
  assigns \result, errno \from indirect:flags;
  ensures valid_fd_or_error: \result == -1 || 0 <= \result < __FC_MAX_OPEN_FILES;
*/
extern int inotify_init1(int flags);

/*@
  requires valid_fd: 0 <= fd < __FC_MAX_OPEN_FILES;
  requires valid_pathname: valid_read_string(pathname);
  //missing: assigns 'watch list of fd' \from pathname[0 ..], mask;
  assigns \result, errno \from indirect:fd, indirect:pathname[0 ..],
                               indirect:mask;
  ensures watch_descriptor_or_error: \result == -1 || \result >= 0;
*/
extern int inotify_add_watch(int fd, const char *pathname, uint32_t mask);

/*@
  requires valid_fd: 0 <= fd < __FC_MAX_OPEN_FILES;
  //missing: assigns 'watch list of fd' \from wd;
  assigns \result, errno \from indirect:fd, indirect:wd;
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int inotify_rm_watch(int fd, int wd);

__END_DECLS
__POP_FC_STDLIB
#endif
