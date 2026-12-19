/**************************************************************************/
/*                                                                        */
/*  SPDX-License-Identifier LGPL-2.1                                      */
/*  Copyright (C)                                                         */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  */
/*                                                                        */
/**************************************************************************/

/* ISO C: 7.19 */
#ifndef __FC_STDIO_H
#define __FC_STDIO_H
#include "features.h"
__PUSH_FC_STDLIB
#include "__fc_string_axiomatic.h"
#include <stdarg.h>
#include <stddef.h>
#include <errno.h>
#include "__fc_define_at.h"
#include "__fc_define_fds.h"
#include "__fc_define_stat.h"
#include "__fc_define_fpos_t.h"
#include "__fc_define_file.h"
#include "__fc_define_null.h"
#include "__fc_define_eof.h"
#include "__fc_define_ssize_t.h"

#define _IOFBF 0
#define _IOLBF 1
#define _IONBF 2

#define BUFSIZ __FC_BUFSIZ
#define FOPEN_MAX __FC_FOPEN_MAX
#define FILENAME_MAX __FC_FILENAME_MAX
#ifndef __FC_L_tmpnam
#error machdep should have defined __FC_L_tmpnam!
#endif
#define L_tmpnam __FC_L_tmpnam

#ifdef _POSIX_C_SOURCE
#ifndef __FC_L_ctermid
#error a machdep with defined _POSIX_C_SOURCE should also define __FC_L_ctermid!
#endif
#define L_ctermid __FC_L_ctermid
#endif

#include "__fc_define_seek_macros.h"

#define TMP_MAX __FC_TMP_MAX

__BEGIN_DECLS

/* __fc_stderr, __fc_stdin and __fc_stdout are declared in __fc_define_file.h
   so that <wchar.h> can use them without exposing these ISO C macros. */

#define stderr (__fc_stderr)

#define stdin (__fc_stdin)

#define stdout (__fc_stdout)

/*
  Note: currently some functions only consider the __fc_FILE_id field of FILE.
        This models the fact that operations on different files are considered
        non-interferent between them.
*/

/*@ // missing: assigns 'filesystem' \from filename[0..];
    // missing: assigns errno one of several possible values
  requires valid_filename: valid_read_string(filename);
  assigns \result \from indirect:filename[0..strlen(filename)];
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int remove(const char *filename);

/*@ // missing: assigns 'filesystem' \from old_name[0..], new_name[0..];
    // missing: assigns errno one of 21 different possible values
  requires valid_old_name: valid_read_string(old_name);
  requires valid_new_name: valid_read_string(new_name);
  assigns \result \from indirect:old_name[0..strlen(old_name)],
                        indirect:new_name[0..strlen(new_name)];
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int rename(const char *old_name, const char *new_name);

/*@ // missing: assigns 'filesystem' \from old_name[0..], new_name[0..];
    // missing: assigns errno one of 21 different possible values
  requires valid_olddirfd: olddirfd == AT_FDCWD ||
                           0 <= olddirfd < __FC_MAX_OPEN_FILES;
  requires valid_newdirfd: newdirfd == AT_FDCWD ||
                           0 <= newdirfd < __FC_MAX_OPEN_FILES;
  requires valid_old_name: valid_read_string(old_name);
  requires valid_new_name: valid_read_string(new_name);
  assigns \result \from indirect:old_name[0..strlen(old_name)],
                        indirect:new_name[0..strlen(new_name)],
                        indirect:olddirfd, indirect:newdirfd;
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int renameat(int olddirfd, const char *old_name,
                    int newdirfd, const char *new_name);

/*@ // missing: assigns 'filesystem' \from old_name[0..], new_name[0..];
    // missing: assigns errno one of 21 different possible values
    // missing: specific flags validation
  requires valid_olddirfd: olddirfd == AT_FDCWD ||
                           0 <= olddirfd < __FC_MAX_OPEN_FILES;
  requires valid_newdirfd: newdirfd == AT_FDCWD ||
                           0 <= newdirfd < __FC_MAX_OPEN_FILES;
  requires valid_old_name: valid_read_string(old_name);
  requires valid_new_name: valid_read_string(new_name);
  requires valid_flags: flags >= 0;
  assigns \result \from indirect:old_name[0..strlen(old_name)],
                        indirect:new_name[0..strlen(new_name)],
                        indirect:olddirfd, indirect:newdirfd;
  ensures result_ok_or_error: \result == 0 || \result == -1;
*/
extern int renameat2(int olddirfd, const char *old_name,
                     int newdirfd, const char *new_name,
                     int flags);

__FC_EXTERN FILE __fc_fopen[__FC_FOPEN_MAX];

/*@
  assigns \result \from &__fc_fopen;
  ensures result_null_or_valid_fd:
    \result == \null || (\subset(\result,&__fc_fopen[0 .. __FC_FOPEN_MAX-1]));
*/
extern FILE *tmpfile(void);

__FC_EXTERN char __fc_tmpnam[L_tmpnam];

/*@
  // Note: the tmpnam example in POSIX uses an array of size L_tmpnam+1
  // missing: assigns __fc_tmpnam[0..L_tmpnam] \from 'PRNG and internal state'
  // missing: if called more than TMP_MAX, behavior is implementation-defined
  requires valid_s_or_null: s == \null || \valid(s+(0 .. L_tmpnam));
  assigns __fc_tmpnam[0 .. L_tmpnam - 1] \from __fc_tmpnam[0 .. L_tmpnam - 1],
                                             indirect:s;
  assigns s[0 .. L_tmpnam] \from indirect:s, __fc_tmpnam[0 .. L_tmpnam - 1];
  assigns \result \from s, &__fc_tmpnam;
  ensures result_string_or_null: \result == \null || \result == s ||
                                 \result == &__fc_tmpnam[0];
*/
extern char *tmpnam(char *s);

/*@
  // missing: assigns errno
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:stream, indirect:*stream;
  ensures result_zero_or_EOF: \result == 0 || \result == EOF;
*/
extern int fclose(FILE *stream);

/*@
  // missing: assigns errno
  requires null_or_valid_stream: stream == \null || \valid_read(stream);
  ensures result_zero_or_EOF: \result == 0 || \result == EOF;
  assigns \result
    \from indirect:*stream, indirect:__fc_fopen[0 .. __FC_FOPEN_MAX-1];
  assigns *stream, __fc_fopen[0 .. __FC_FOPEN_MAX-1]
    \from indirect:stream, *stream,
          __fc_fopen[0 .. __FC_FOPEN_MAX-1]; // may flush ALL open streams
  behavior flush_all:
    assumes all_streams: stream == \null;
    assigns __fc_fopen[0 .. __FC_FOPEN_MAX-1]
      \from __fc_fopen[0 .. __FC_FOPEN_MAX-1]; // flush ALL open streams
    assigns \result \from indirect:__fc_fopen[0 .. __FC_FOPEN_MAX-1];
  behavior flush_stream:
    assumes single_stream: stream != \null;
    assigns *stream \from *stream;
    assigns \result \from indirect:*stream;
  complete behaviors;
  disjoint behaviors;
 */
extern int fflush(FILE *stream);

/*@
  requires valid_filename: valid_read_string(filename);
  requires valid_mode: valid_read_string(mode);
  assigns \result \from indirect:filename[0..strlen(filename)],
                        indirect:mode[0..strlen(mode)], &__fc_fopen;
  ensures result_null_or_valid_fd:
    \result==\null || (\subset(\result,&__fc_fopen[0 .. __FC_FOPEN_MAX-1])) ;
*/
extern FILE *fopen(const char * restrict filename,
     const char * restrict mode);

/*@
  requires valid_mode: valid_read_string(mode);
  assigns \result \from indirect:fd,
                        indirect:mode[0..strlen(mode)],
                        indirect:__fc_fopen[fd], &__fc_fopen;
  assigns __fc_fopen[fd] \from indirect:fd,
                               indirect:mode[0..strlen(mode)],
                               indirect:__fc_fopen[fd];
  ensures result_null_or_valid_fd:
    \result == \null || (\subset(\result,&__fc_fopen[0 .. __FC_FOPEN_MAX-1])) ;
 */
extern FILE *fdopen(int fd, const char *mode);

/*@
  requires valid_filename: valid_read_string(filename);
  requires valid_mode: valid_read_string(mode);
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:filename[..], indirect:mode[..], stream;
  assigns *stream \from indirect:filename[..], indirect:mode[..],
                        indirect:*stream, indirect:stream;
  ensures result_null_or_stream:
    \result == \null || \result == stream;
*/
extern FILE *freopen(const char * restrict filename,
              const char * restrict mode,
              FILE * restrict stream);

/*@ assigns *stream \from buf; */
extern void setbuf(FILE * restrict stream,
     char * restrict buf);

/*@ assigns *stream \from buf,mode,size; */
extern int setvbuf(FILE * restrict stream,
     char * restrict buf,
     int mode, size_t size);

/*@
  // Axiomatic used by the Variadic module to generate specifications
  // for some functions, e.g. snprintf().
  axiomatic format_length {
    //TODO: this logic function will be extended to handle variadic formats
    logic integer format_length{L}(char *format)
      reads format[0..strlen(format)];
  } */

// Direct specifications for variadic functions are unsupported;
// use the Variadic module instead.
extern int fprintf(FILE * restrict stream,
     const char * restrict format, ...);
extern int fscanf(FILE * restrict stream,
     const char * restrict format, ...);
extern int printf(const char * restrict format, ...);
extern int scanf(const char * restrict format, ...);
extern int snprintf(char * restrict s, size_t n,
    const char * restrict format, ...);
extern int sprintf(char * restrict s,
     const char * restrict format, ...);
extern int sscanf(const char * restrict s,
     const char * restrict format, ...);

/*@ assigns *stream \from format[..], indirect: arg;
    assigns \result \from indirect:format[..], indirect:arg;
*/
extern int vfprintf(FILE * restrict stream,
     const char * restrict format,
     va_list arg);

/*@ assigns *stream \from format[..], *stream;
// TODO: assign arg too. */
extern int vfscanf(FILE * restrict stream,
     const char * restrict format,
     va_list arg);

/*@ assigns *__fc_stdout \from arg; */
extern int vprintf(const char * restrict format,
     va_list arg);

/*@ assigns *__fc_stdin \from format[..];
// TODO: assign arg too. */
extern int vscanf(const char * restrict format,
     va_list arg);

/*@ assigns s[0..n-1] \from format[..], arg;
 */
extern int vsnprintf(char * restrict s, size_t n,
     const char * restrict format,
     va_list arg);

/*@ assigns s[0..] \from format[..], arg;
 */
extern int vsprintf(char * restrict s,
     const char * restrict format,
     va_list arg);

/*@ //missing: assigns arg
  assigns \result \from indirect:s[0..], indirect:format[0..], indirect:arg; */
extern int vsscanf(const char * restrict s,
     const char * restrict format, va_list arg);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from *stream;
  assigns \result \from indirect:*stream;
  ensures result_uchar_or_eof: 0 <= \result <= __FC_UCHAR_MAX || \result == EOF;
 */
extern int fgetc(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  requires room_s: \valid(s+(0..size-1));
  assigns s[0..size-1] \from indirect:size, indirect:*stream;
  assigns \result \from s, indirect:size, indirect:*stream;
  ensures result_null_or_same: \result == \null || \result == s;
  ensures initialization:at_least_one:\result != \null ==> \initialized(&s[0]);
          // the return value does not tell how many characters were written,
          // so we can only ensure the first one was initialized
  ensures terminated_string_on_success:
    \result != \null ==> valid_string(s);
 */
extern char *fgets(char * restrict s, int size,
    FILE * restrict stream);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from c, *stream;
  assigns \result \from indirect:*stream;
*/
extern int fputc(int c, FILE *stream);

/*@
  requires valid_string_s: valid_read_string(s);
  assigns *stream \from s[0..strlen(s)], *stream;
  assigns \result \from indirect:s[0..strlen(s)], indirect:*stream;
*/
extern int fputs(const char * restrict s,
     FILE * restrict stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result, *stream \from *stream;
*/
extern int getc(FILE *stream);

/*@
  assigns \result, *__fc_stdin \from *__fc_stdin;
*/
extern int getchar(void);

// Number of characters that will read by gets()
/*@
  axiomatic GetsLength {
    logic size_t gets_length{L}(FILE *f) reads *f;
  }
*/

/*@
  requires room_s: \valid(s+(0..gets_length(__fc_stdin)));
  assigns s[0..gets_length(__fc_stdin)] \from *__fc_stdin ;
  assigns \result \from s, *__fc_stdin;
  assigns *__fc_stdin \from *__fc_stdin;
  ensures result_null_or_same: \result == s || \result == \null;
 */
extern char *gets(char *s);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from c, *stream;
  assigns \result \from indirect:*stream;
*/
extern int putc(int c, FILE *stream);

/*@
  assigns *__fc_stdout \from c, *__fc_stdout;
  assigns \result \from indirect:*__fc_stdout;
*/
extern int putchar(int c);

/*@
  requires valid_string_s: valid_read_string(s);
  assigns *__fc_stdout \from s[0..strlen(s)], *__fc_stdout;
  assigns \result \from indirect:s[0..strlen(s)], indirect:*__fc_stdout;
*/
extern int puts(const char *s);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from indirect:c;
  assigns \result \from indirect:c, indirect:*stream;
  ensures result_ok_or_error: \result == (unsigned char)c || \result == EOF;
*/
extern int ungetc(int c, FILE *stream);

/*@
  requires valid_ptr_block: \valid(((char*)ptr)+(0..(nmemb*size)-1));
  requires valid_stream: \valid(stream);
  assigns *(((char*)ptr)+(0..(nmemb*size)-1)), *stream
    \from indirect:size, indirect:nmemb, indirect:*stream;
  assigns \result \from size, indirect:*stream;
  ensures size_read: \result <= nmemb;
  ensures initialization: \initialized(((char*)ptr)+(0..(\result*size)-1));
*/
extern size_t fread(void * restrict ptr,
     size_t size, size_t nmemb,
     FILE * restrict stream);

/*@
  requires valid_ptr_block: \valid_read(((char*)ptr)+(0..(nmemb*size)-1));
  requires valid_stream: \valid(stream);
  assigns *stream, \result \from indirect:*(((char*)ptr)+(0..(nmemb*size)-1));
  ensures size_written: \result <= nmemb;
*/
extern size_t fwrite(const void * restrict ptr,
     size_t size, size_t nmemb,
     FILE * restrict stream);

/*@
  requires valid_stream: \valid(stream);
  requires valid_pos: \valid(pos);
  assigns \result, *pos, errno \from errno, indirect:*stream;
  ensures initialization:pos: \result == 0 ==> \initialized(pos);
 */
extern int fgetpos(FILE * restrict stream,
     fpos_t * restrict pos);

/*@
  requires valid_stream: \valid(stream);
  requires whence_enum: whence == SEEK_SET || whence == SEEK_CUR || whence == SEEK_END;
  assigns *stream \from *stream, indirect:offset, indirect:whence;
  assigns \result, errno \from errno, indirect:*stream, indirect:offset,
                                    indirect:whence;
  ensures success_or_error:
    (\result == 0 && errno == \old(errno)) ||
    (\result == -1 && errno \in {EAGAIN, EBADF, EFBIG, EINTR, EINVAL, EIO,
                                 ENOSPC, EOVERFLOW, EPIPE, ESPIPE, ENXIO});
*/
extern int fseek(FILE *stream, long int offset, int whence);

/*@
  requires valid_stream: \valid(stream);
  requires whence_enum: whence == SEEK_SET || whence == SEEK_CUR || whence == SEEK_END;
  assigns *stream \from *stream, indirect:offset, indirect:whence;
  assigns \result, errno \from errno, indirect:*stream, indirect:offset,
                                    indirect:whence;
  ensures success_or_error:
    (\result == 0 && errno == \old(errno)) ||
    (\result == -1 && errno \in {EAGAIN, EBADF, EFBIG, EINTR, EINVAL, EIO,
                                 ENOSPC, EOVERFLOW, EPIPE, ESPIPE, ENXIO});
*/
extern int fseeko(FILE *stream, off_t offset, int whence);

/*@
  requires valid_stream: \valid(stream);
  requires valid_pos: \valid_read(pos);
  requires initialization:pos: \initialized(pos);
  assigns *stream \from *pos;
  assigns \result \from indirect:*stream, indirect:*pos;
  assigns errno \from errno, indirect:*stream, indirect:*pos;
  ensures success_or_error:
    (\result == 0 && errno == \old(errno)) ||
    (\result == -1 && errno \in {EAGAIN, EBADF, EFBIG, EINTR, EIO,
                                 ENOSPC, EPIPE, ESPIPE, ENXIO});
*/
extern int fsetpos(FILE *stream, const fpos_t *pos);

/*@
  requires valid_stream: \valid(stream);
  assigns \result, errno \from errno, indirect:*stream ;
  ensures success_or_error:
    (\result == -1 && errno \in {EBADF, EOVERFLOW, ESPIPE}) ||
    (\result >= 0 && errno == \old(errno));
*/
extern long int ftell(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result, errno \from errno, indirect:*stream ;
  ensures success_or_error:
    (\result == -1 && errno \in {EBADF, EOVERFLOW, ESPIPE}) ||
    (\result >= 0 && errno == \old(errno));
*/
extern off_t ftello(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from \nothing;
 */
extern void rewind(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream  \from \nothing;
 */
extern void clearerr(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int feof(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int fileno(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from \nothing;
*/
extern void flockfile(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from \nothing;
*/
extern void funlockfile(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result,*stream \from \nothing;
*/
extern int ftrylockfile(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int ferror(FILE *stream);

/*@
  requires valid_string_s: s == \null || valid_read_string(s);
  assigns *__fc_stderr \from *__fc_stderr, errno, indirect:s, s[0..];
 */
extern void perror(const char *s);

/*@
  requires valid_stream: \valid(stream);
  assigns \result,*stream \from *stream;
*/
extern int getc_unlocked(FILE *stream);

/*@
  assigns \result \from *__fc_stdin;
 */
extern int getchar_unlocked(void);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream \from c;
  assigns \result \from indirect:*stream;
*/
extern int putc_unlocked(int c, FILE *stream);

/*@
  assigns *__fc_stdout \from c;
  assigns \result \from indirect:*__fc_stdout;
 */
extern int putchar_unlocked(int c);

/*@
  requires valid_stream: \valid(stream);
  assigns *stream  \from \nothing;
*/
extern void clearerr_unlocked(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int feof_unlocked(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int ferror_unlocked(FILE *stream);

/*@
  requires valid_stream: \valid(stream);
  assigns \result \from indirect:*stream;
*/
extern int fileno_unlocked(FILE *stream);

/*@
  assigns \result \from indirect:*stream;
*/
extern int fflush_unlocked(FILE *stream);

/*@
  assigns \result \from indirect:*stream;
*/
extern int fgetc_unlocked(FILE *stream);

/*@
  assigns \result \from c, indirect:*stream;
*/
extern int fputc_unlocked(int c, FILE *stream);

/*@
  assigns \result, ((char*)ptr)[0 .. (n * size)-1] \from indirect:size,
    indirect:n, indirect:*stream;
*/
extern size_t fread_unlocked(void *ptr, size_t size, size_t n,
                             FILE *stream);

/*@
  assigns \result \from indirect:((char*)ptr)[0 .. (n * size)-1], indirect:size,
    indirect:n, indirect:*stream;
*/
extern size_t fwrite_unlocked(const void *ptr, size_t size, size_t n,
                              FILE *stream);

/*@
  assigns \result, s[0 .. n-1] \from indirect:*stream;
*/
extern char *fgets_unlocked(char *s, int n, FILE *stream);

/*@
  assigns \result \from indirect:s[0..], indirect:*stream;
*/
extern int fputs_unlocked(const char *s, FILE *stream);

extern int dprintf(int fd, const char *restrict format, ...);

/*@ ghost __FC_EXTERN int __fc_pipe_status; */
/*@ axiomatic pipe_streams {
  predicate is_open_pipe{L}(FILE *stream) reads __fc_pipe_status;
} */

/*@
  requires valid_command: valid_read_string(command);
  requires valid_mode: valid_read_string(mode);
  assigns \result \from indirect:*command, indirect:*mode, &__fc_fopen;
  assigns __fc_fopen[0..] \from indirect:*command, indirect:*mode,
    __fc_fopen[0..];
  assigns __fc_pipe_status \from indirect:*command, indirect:*mode,
    __fc_pipe_status;
  ensures result_error_or_valid_open_pipe:
    \result == \null ||
    (\subset(\result,&__fc_fopen[0 .. __FC_FOPEN_MAX-1]) &&
     is_open_pipe(\result));
*/
extern FILE *popen(const char *command, const char *mode);

/*@
  requires valid_stream: \valid(stream);
  requires open_pipe: is_open_pipe(stream);
  assigns \result \from indirect:*stream;
  assigns __fc_pipe_status \from indirect:*stream, __fc_pipe_status;
  ensures closed_stream: !is_open_pipe(stream);
*/
extern int pclose(FILE *stream);

// This file may be included by non-POSIX machdeps, which do not define
// ssize_t, so we must check it
#ifdef _POSIX_C_SOURCE
/*@ assigns (*lineptr)[0 .. *n-1], *n, *stream, \result \from *stream; */
extern ssize_t getline(char **lineptr, size_t *n, FILE *stream);
/*@ assigns (*lineptr)[0 .. *n-1], *n, *stream, \result \from *stream; */
extern ssize_t getdelim(char **lineptr, size_t *n, int delim, FILE *stream);
#endif

// POSIX extension
/*@
  requires valid_or_null_buff: buf == \null || \valid((char*)buf + (0 .. size-1));
  requires valid_mode: valid_read_string(mode);
  allocates buf;
  assigns errno \from indirect: buf, indirect: size,
                           indirect: mode[0..strlen(mode)];
  assigns \result \from &__fc_fopen,
  indirect: buf, indirect: size, indirect: mode[0..strlen(mode)];
  ensures result_error_or_valid:
    \result == \null || \result \in &__fc_fopen[0 .. __FC_FOPEN_MAX-1];
  ensures errno_set:
    errno == \old(errno) ||
    errno \in {EINVAL, EMFILE, ENOMEM};
*/
extern FILE *fmemopen(void *restrict buf, size_t size,
                      const char *restrict mode);

// Non-POSIX; allocates memory, so requires 'stdio.c' to be included

#include "__fc_alloc_axiomatic.h"

/*@
  requires valid_strp: \valid(strp);
  requires valid_fmt: valid_read_string(fmt);
  allocates *strp;
  assigns __fc_heap_status \from indirect:fmt[0 ..], __fc_heap_status;
  assigns \result \from indirect:fmt[0 ..], indirect:__fc_heap_status;
  assigns *strp \from fmt[0 ..], indirect:__fc_heap_status;
  //missing: variadic arguments
  ensures result_error_or_written_bytes: \result == -1 || \result >= 0;
*/
extern int asprintf(char **strp, const char *fmt, ...);

// GNU extension
/*@
  requires valid_strp: \valid(strp);
  requires valid_fmt: valid_read_string(fmt);
  allocates *strp;
  assigns __fc_heap_status
    \from indirect:fmt[0 ..], indirect:ap, __fc_heap_status;
  assigns \result \from indirect:fmt[0 ..], indirect:__fc_heap_status;
  assigns *strp \from fmt[0 ..], ap, indirect:__fc_heap_status;
  //missing: variadic arguments
  ensures result_error_or_written_bytes: \result == -1 || \result >= 0;
*/
extern int vasprintf(char **restrict strp, const char *restrict fmt,
                     va_list ap);

#ifdef L_ctermid
__FC_EXTERN char __fc_ctermid[L_ctermid];

/*@
  assigns \result \from &__fc_ctermid, s;
  assigns __fc_ctermid[0..] \from __fc_ctermid[0..];
  assigns s[0..] \from indirect:s;
  behavior null_buf:
    assumes s_null: s == \null;
    assigns \result \from &__fc_ctermid;
    assigns __fc_ctermid[0..] \from __fc_ctermid[0..];
  behavior user_buf:
    assumes s_non_null: s != \null;
    requires valid_buf: \valid(s);
    assigns \result \from s;
    assigns s[0..] \from \nothing;
  complete behaviors;
  disjoint behaviors;
*/
extern char *ctermid(char *s);
#endif

// Note: since L_cuserid has been removed from POSIX since Issue 6,
// we will not add it to our machdep.
__FC_EXTERN char __fc_cuserid[9];

/*@
  assigns \result \from &__fc_cuserid, s;
  assigns __fc_cuserid[0..8] \from __fc_cuserid[0..8];
  assigns s[0..8] \from indirect:s;
  behavior null_buf:
    assumes s_null: s == \null;
    assigns \result \from &__fc_cuserid;
    assigns __fc_cuserid[0..8] \from __fc_cuserid[0..8];
  behavior user_buf:
    assumes s_non_null: s != \null;
    requires valid_buf: \valid(s + (0 .. 8));
    assigns \result \from s;
    assigns s[0..8] \from \nothing;
  complete behaviors;
  disjoint behaviors;
*/
extern char *cuserid(char *s);

__END_DECLS

__POP_FC_STDLIB
#endif
