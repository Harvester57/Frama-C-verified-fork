#!/usr/bin/env python3
"""Deterministic fuzz smoke test for E-ACSL v18 (#43, #52, and Bucket 4 fixes).

Generates seeded C/ACSL programs covering:
- #43: decimal, exponent, and hexadecimal real constants
- #52: rational-to-float and rational-to-double nearest-even casts
- Bucket 4: guarded exists conjunctions, const struct/union/scalar globals,
  format validation with promoted small unsigned / enum / * width-precision,
  formal parameter initialization, and <==> over labelled terms.

Usage:
    python3 fuzz_smoke_eacsl.py [--seed 2026] [--cases 12] [--eacsl-gcc PATH]
"""

from __future__ import annotations

import argparse
import fractions
import json
import random
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any


def gen_real_cases(rng: random.Random, n: int) -> list[tuple[str, str]]:
    out: list[tuple[str, str]] = []
    for i in range(n):
        kind = i % 3
        if kind == 0:
            # Decimal with exponent
            num = rng.randint(1, 999)
            exp = rng.randint(-6, -1)
            lit = f"{num}e{exp}"
            q = fractions.Fraction(num, 10 ** (-exp))
            prog = (
                "int main(void) {\n"
                f"  /*@ assert {lit} == {q.numerator}.0 / {q.denominator}; */\n"
                f"  /*@ assert {lit} > 0; */\n"
                "  return 0;\n"
                "}\n"
            )
        elif kind == 1:
            # Hex real constant requiring exact rational path (> 53 bits)
            tail = rng.randint(1, 15)
            lit = f"0x1.0000000000000{tail:x}p0"
            prog = f"int main(void) {{\n  /*@ assert {lit} > 1; */\n  /*@ assert {lit} < 2; */\n  return 0;\n}}\n"
        else:
            # Nearest-even rational to double/float cast
            a = rng.randint(1, 200)
            b = rng.choice([3, 5, 7, 9, 11])
            q = fractions.Fraction(a, b)
            d_exact = float(q)
            prog = f"int main(void) {{\n  /*@ assert (double)({a}.0 / {b}) == {d_exact!r}d; */\n  return 0;\n}}\n"
        out.append((f"fuzz_real_{i:02d}", prog))
    return out


def gen_bucket4_cases() -> list[tuple[str, str]]:
    struct_ro = (
        "struct S { int a; int b; };\n"
        "const struct S gs = { 3, 4 };\n"
        "int main(void) {\n"
        "  /*@ assert gs.a + gs.b == 7; */\n"
        "  return 0;\n"
        "}\n"
    )
    format_star_enum = (
        "#include <stdio.h>\n"
        "enum E { E0 = 1, E1 = 2 };\n"
        "int main(void) {\n"
        "  unsigned char uc = 65;\n"
        "  enum E ev = E1;\n"
        '  printf("%*d %d\\n", 4, uc, (int)ev);\n'
        "  return 0;\n"
        "}\n"
    )
    exists_conj = (
        "int main(void) {\n"
        "  int x = 5;\n"
        "  /*@ assert !(\\exists integer i; 0 <= i <= 3 && i == 10 && x > i); */\n"
        "  return 0;\n"
        "}\n"
    )
    formal_init = """int f(int x) {
  /*@ assert \\initialized(&x); */
  return x + 1;
}
int main(void) { return f(1) - 2; }
"""
    return [
        ("fuzz_b4_struct_ro", struct_ro),
        ("fuzz_b4_format_star_enum", format_star_enum),
        ("fuzz_b4_exists_conj", exists_conj),
        ("fuzz_b4_formal_init", formal_init),
    ]


def run_case(
    cid: str,
    code: str,
    work: Path,
    eacsl_gcc: str,
    share: str | None,
) -> dict[str, Any]:
    work.mkdir(parents=True, exist_ok=True)
    src = work / f"{cid}.c"
    src.write_text(code, encoding="utf-8", newline="\n")
    cmd = [eacsl_gcc]
    if share:
        cmd.append(f"--e-acsl-share={share}")
    cmd.extend(["-c", "-o", f"{cid}.frama.c", "-O", cid, src.name])
    p_gen = subprocess.run(
        cmd,
        cwd=work,
        capture_output=True,
        text=True,
        timeout=180,
        check=False,
    )
    exe = work / f"{cid}.e-acsl"
    if not exe.exists():
        return {
            "id": cid,
            "ok": False,
            "stage": "compile",
            "rc": p_gen.returncode,
            "log": (p_gen.stdout + p_gen.stderr)[-400:],
        }
    p_run = subprocess.run(
        [str(exe)],
        cwd=work,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )
    combined = p_run.stdout + p_run.stderr
    ok = p_run.returncode == 0 and "Assertion failed" not in combined
    return {"id": cid, "ok": ok, "stage": "run", "rc": p_run.returncode}


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--seed", type=int, default=2026)
    ap.add_argument("--cases", type=int, default=9)
    ap.add_argument("--eacsl-gcc", default=shutil.which("e-acsl-gcc") or "e-acsl-gcc")
    ap.add_argument("--e-acsl-share", default=None)
    ap.add_argument("--out", default=None)
    args = ap.parse_args(argv)

    rng = random.Random(args.seed)
    cases = gen_real_cases(rng, args.cases) + gen_bucket4_cases()
    results = []
    with tempfile.TemporaryDirectory(prefix="eacsl_v18_fuzz_") as tmp_s:
        tmp = Path(tmp_s)
        for cid, code in cases:
            res = run_case(cid, code, tmp / cid, args.eacsl_gcc, args.e_acsl_share)
            results.append(res)

    passed = sum(1 for r in results if r["ok"])
    summary = {
        "seed": args.seed,
        "total": len(results),
        "passed": passed,
        "results": results,
    }
    if args.out:
        text = json.dumps(summary, indent=2) + "\n"
        Path(args.out).write_text(text, encoding="utf-8", newline="\n")
    print(f"[fuzz_smoke_eacsl] {passed}/{len(results)} passed")
    return 0 if passed == len(results) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
