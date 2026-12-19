/**************************************************************************/
/*                                                                        */
/*  SPDX-License-Identifier LGPL-2.1                                      */
/*  Copyright (C)                                                         */
/*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  */
/*                                                                        */
/**************************************************************************/

#ifndef __FC_ICONV_H
#define __FC_ICONV_H
#include "features.h"
__PUSH_FC_STDLIB
#include "__fc_define_size_t.h"
#include <errno.h>

__BEGIN_DECLS

typedef void * iconv_t;

/*@
  requires valid_or_null_inbuf_ptr: inbuf == \null || \valid_read(inbuf);
  requires initialization:inbuf_ptr: inbuf == \null || \initialized(inbuf);
  requires valid_or_null_outbuf_ptr: outbuf == \null || \valid_read(outbuf);
  requires initialization:outbuf_ptr: outbuf == \null || \initialized(outbuf);
  assigns (*outbuf)[0 .. *outbytesleft-1]
    \from indirect:cd, (*inbuf)[0 .. *inbytesleft-1],
          indirect:inbuf, indirect:*inbuf,
          indirect:inbytesleft, indirect:*inbytesleft,
          indirect:outbuf, indirect:*outbuf,
          indirect:outbytesleft, indirect:*outbytesleft;
  assigns *inbuf
    \from *inbuf, indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
          indirect:inbuf, indirect:inbytesleft, indirect:*inbytesleft,
          indirect:outbuf, indirect:outbytesleft, indirect:*outbytesleft;
  assigns *outbuf
    \from *outbuf, indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
          indirect:inbuf, indirect:inbytesleft, indirect:*inbytesleft,
          indirect:outbuf, indirect:outbytesleft, indirect:*outbytesleft;
  assigns *inbytesleft, *outbytesleft, \result, errno
    \from indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
          indirect:inbuf, indirect:*inbuf,
          indirect:inbytesleft, indirect:*inbytesleft,
          indirect:outbuf, indirect:*outbuf,
          indirect:outbytesleft, indirect:*outbytesleft;

  behavior convert:
    assumes has_input: inbuf != \null && *inbuf != \null;
    requires valid_inbuf_ptr: \valid(inbuf);
    requires valid_inbytesleft: \valid(inbytesleft);
    requires initialization:inbytesleft: \initialized(inbytesleft);
    requires valid_outbuf_ptr: \valid(outbuf);
    requires valid_outbytesleft: \valid(outbytesleft);
    requires initialization:outbytesleft: \initialized(outbytesleft);
    requires valid_inbuf: \valid_read((*inbuf) + (0 .. *inbytesleft-1));
    requires valid_outbuf: \valid((*outbuf) + (0 .. *outbytesleft-1));
    assigns (*outbuf)[0 .. *outbytesleft-1]
      \from indirect:cd, (*inbuf)[0 .. *inbytesleft-1],
            indirect:*inbuf, indirect:*inbytesleft,
            indirect:*outbuf, indirect:*outbytesleft;
    assigns *inbuf
      \from *inbuf, indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
            indirect:*inbytesleft, indirect:*outbytesleft;
    assigns *outbuf
      \from *outbuf, indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
            indirect:*inbytesleft, indirect:*outbytesleft;
    assigns *inbytesleft, *outbytesleft, \result, errno
      \from indirect:cd, indirect:(*inbuf)[0 .. *inbytesleft-1],
            indirect:*inbytesleft, indirect:*outbytesleft;
    ensures inbytesleft_bound: *inbytesleft <= \old(*inbytesleft);
    ensures outbytesleft_bound: *outbytesleft <= \old(*outbytesleft);
    ensures inbuf_bound:
      \subset(*inbuf, \old(*inbuf) + (0 .. \old(*inbytesleft)));
    ensures outbuf_bound:
      \subset(*outbuf, \old(*outbuf) + (0 .. \old(*outbytesleft)));
    ensures inbuf_advanced:
      *inbuf == \old(*inbuf) + (\old(*inbytesleft) - *inbytesleft);
    ensures outbuf_advanced:
      *outbuf == \old(*outbuf) + (\old(*outbytesleft) - *outbytesleft);
    ensures initialization:output_written:
      \initialized(\old(*outbuf) +
                   (0 .. \old(*outbytesleft) - *outbytesleft - 1));

  behavior flush_shift:
    assumes no_input_with_output:
      (inbuf == \null || *inbuf == \null) &&
      outbuf != \null && *outbuf != \null;
    requires valid_outbuf_ptr: \valid(outbuf);
    requires valid_outbytesleft: \valid(outbytesleft);
    requires initialization:outbytesleft: \initialized(outbytesleft);
    requires valid_outbuf: \valid((*outbuf) + (0 .. *outbytesleft-1));
    assigns (*outbuf)[0 .. *outbytesleft-1]
      \from indirect:cd, indirect:*outbuf, indirect:*outbytesleft;
    assigns *outbuf
      \from *outbuf, indirect:cd, indirect:*outbytesleft;
    assigns *outbytesleft, \result, errno
      \from indirect:cd, indirect:*outbytesleft;
    ensures outbytesleft_bound: *outbytesleft <= \old(*outbytesleft);
    ensures outbuf_bound:
      \subset(*outbuf, \old(*outbuf) + (0 .. \old(*outbytesleft)));
    ensures outbuf_advanced:
      *outbuf == \old(*outbuf) + (\old(*outbytesleft) - *outbytesleft);
    ensures initialization:output_written:
      \initialized(\old(*outbuf) +
                   (0 .. \old(*outbytesleft) - *outbytesleft - 1));

  behavior reset_shift:
    assumes no_input_no_output:
      (inbuf == \null || *inbuf == \null) &&
      (outbuf == \null || *outbuf == \null);
    assigns \result, errno \from indirect:cd;

  complete behaviors;
  disjoint behaviors;
*/
extern size_t iconv(iconv_t cd, char **restrict inbuf,
                    size_t *restrict inbytesleft,
                    char **restrict outbuf,
                    size_t *restrict outbytesleft);

/*@
  assigns \result, errno \from indirect:cd;
  ensures result_zero_or_neg: \result == 0 || \result == -1;
*/
extern int iconv_close(iconv_t cd);

/*@
  assigns \result, errno \from indirect:tocode[0..], indirect:fromcode[0..];
*/
extern iconv_t iconv_open(const char *tocode, const char *fromcode);

__END_DECLS

__POP_FC_STDLIB
#endif
