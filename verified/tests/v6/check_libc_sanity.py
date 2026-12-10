#!/usr/bin/env python3
"""Sanity-check modified share/libc/ headers under Eva, WP, and E-ACSL to verify
zero annotation parse errors and zero contract contradictions (no false-Valid
\\false checks).

Usage:
    check_libc_sanity.py <out.json>
"""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

EVA_WP_SANITY_C = r"""
#define _GNU_SOURCE
#include <argz.h>
#include <ctype.h>
#include <errno.h>
#include <fenv.h>
#include <float.h>
#include <getopt.h>
#include <inttypes.h>
#include <math.h>
#include <netdb.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/msg.h>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/sendfile.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#include <wchar.h>

void sanity_core_string_math(void) {
  char buf[8] = {0};
  memset(buf, 0xFF, 4);
  void *m = memchr(buf, 0xFF, 4);
  (void)m;
  char non_nul[4] = {'a', 'b', 'c', 'd'};
  char dst[8];
  stpncpy(dst, non_nul, 4);
  size_t sl = strnlen(non_nul, 4);
  (void)sl;
  imaxdiv_t d = imaxdiv(0, -1);
  (void)d;
  int e = 0;
  double fr = frexp(-2.0, &e);
  float sq = sqrtf(2.0f);
  double fm = fmod(1.0, 2.0);
  double a2 = atan2(0.5, 1.0);
  float ex = expf(-90.0f);
  float pw = powf(2.0f, 3.0f);
  (void)fr; (void)sq; (void)fm; (void)a2; (void)ex; (void)pw;
  /*@ check no_contradiction_core_math: \false; */
}

void sanity_fenv_atomic_posix(void) {
  int r1 = fesetenv(FE_DFL_ENV);
  int r2 = feupdateenv(FE_DFL_ENV);
  (void)r1; (void)r2;
  atomic_int ai = -1;
  int v = atomic_load(&ai);
  atomic_store(&ai, 7);
  (void)v;
  struct tm t = {0};
  t.tm_mday = 1;
  char tbuf[8] = {0};
  size_t sn = strftime(tbuf, 0, "%Y", &t);
  (void)sn;
  struct timespec ts;
  int ck = clock_gettime(CLOCK_REALTIME, &ts);
  (void)ck;
  sigset_t ss;
  sigemptyset(&ss);
  int sm = pthread_sigmask(SIG_BLOCK, &ss, 0);
  (void)sm;
  struct rlimit rl = {0, 0};
  int sr = setrlimit(RLIMIT_NOFILE, &rl);
  (void)sr;
  int st = 0;
  pid_t wp = waitpid(-1, &st, WNOHANG);
  (void)wp;
  /*@ check no_contradiction_fenv_posix: \false; */
}

int main(void) {
  sanity_core_string_math();
  sanity_fenv_atomic_posix();
  return 0;
}
"""

EACSL_SANITY_C = r"""
#include <fenv.h>
#include <inttypes.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

int main(void) {
  char buf[4] = {0};
  memset(buf, 0xFF, 4);
  /*@ assert (unsigned char)buf[0] == (unsigned char)0xFF; */
  imaxdiv_t d = imaxdiv(0, -1);
  /*@ assert d.quot == 0 && d.rem == 0; */
  int e = 0;
  double fr = frexp(-2.0, &e);
  /*@ assert fr < 0.0; */
  (void)fr;
  return 0;
}
"""


def _run(cmd: list[str], cwd: Path, timeout: int = 120) -> tuple[int, str]:
    proc = subprocess.run(
        cmd,
        cwd=str(cwd),
        capture_output=True,
        text=True,
        timeout=timeout,
        check=False,
    )
    return proc.returncode, (proc.stdout or "") + "\n" + (proc.stderr or "")


def main() -> int:
    if len(sys.argv) != 2:
        sys.stderr.write("Usage: check_libc_sanity.py <out.json>\n")
        return 2
    out_path = Path(sys.argv[1]).resolve()

    with tempfile.TemporaryDirectory(prefix="v6_libc_sanity_") as tmp_s:
        tmp = Path(tmp_s)
        c_eva_wp = tmp / "libc_sanity.c"
        c_eva_wp.write_text(EVA_WP_SANITY_C, encoding="utf-8", newline="\n")
        c_eacsl = tmp / "libc_eacsl.c"
        c_eacsl.write_text(EACSL_SANITY_C, encoding="utf-8", newline="\n")

        # 1. Eva sanity
        eva_rc, eva_out = _run(["frama-c", str(c_eva_wp), "-eva", "-then", "-report"], tmp)
        eva_no_false_valid = (
            "[  Valid  ] Check 'no_contradiction_core_math'" not in eva_out
            and "[  Valid  ] Check 'no_contradiction_fenv_posix'" not in eva_out
            and "annot-error" not in eva_out
        )
        eva_ok = eva_rc == 0 and eva_no_false_valid

        # 2. WP sanity
        wp_rc, wp_out = _run(
            [
                "frama-c",
                str(c_eva_wp),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-fct",
                "sanity_core_string_math,sanity_fenv_atomic_posix",
                "-then",
                "-report",
            ],
            tmp,
        )
        wp_no_false_valid = (
            "[  Valid  ] Check 'no_contradiction_core_math'" not in wp_out
            and "[  Valid  ] Check 'no_contradiction_fenv_posix'" not in wp_out
            and "annot-error" not in wp_out
        )
        wp_ok = wp_rc == 0 and wp_no_false_valid

        # 3. E-ACSL sanity (parse + instrument)
        eacsl_rc, eacsl_out = _run(
            ["frama-c", str(c_eacsl), "-e-acsl", "-then-last", "-print", "-ocode", str(tmp / "eacsl_out.c")],
            tmp,
        )
        eacsl_ok = eacsl_rc == 0 and "annot-error" not in eacsl_out and (tmp / "eacsl_out.c").exists()

    payload: dict[str, Any] = {
        "passed": eva_ok and wp_ok and eacsl_ok,
        "eva": {
            "passed": eva_ok,
            "rc": eva_rc,
            "no_false_valid": eva_no_false_valid,
            "excerpt": "\n".join([ln for ln in eva_out.splitlines() if ln.strip()][-15:]),
        },
        "wp": {
            "passed": wp_ok,
            "rc": wp_rc,
            "no_false_valid": wp_no_false_valid,
            "excerpt": "\n".join([ln for ln in wp_out.splitlines() if ln.strip()][-15:]),
        },
        "eacsl": {
            "passed": eacsl_ok,
            "rc": eacsl_rc,
            "excerpt": "\n".join([ln for ln in eacsl_out.splitlines() if ln.strip()][-15:]),
        },
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8", newline="\n")
    print(f"[v6_libc_sanity] eva={eva_ok} wp={wp_ok} eacsl={eacsl_ok}")
    return 0 if payload["passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
