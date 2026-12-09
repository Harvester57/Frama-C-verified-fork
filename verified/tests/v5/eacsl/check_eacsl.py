#!/usr/bin/env python3
"""Live reproducer and control checker for Eacsl_core (#182-#191).

Usage:
    check_eacsl.py <reproducers_dir> <out.json>
"""

from __future__ import annotations

import concurrent.futures
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

ISSUES: dict[str, int] = {
    "bug_float_literal_trunc": 182,
    "bug_initialized_empty_range": 183,
    "bug_tif_register_unguarded": 184,
    "bug_range_size_stale_n2": 185,
    "bug_quantif_guard_stale_bound": 186,
    "bug_real_cast_arith_crash": 187,
    "bug_ull_bitfield_gmp_crash": 188,
    "bug_rem_int_min_overflow": 189,
    "bug_runtime_shadow_misaligned": 190,
    "bug_exists_conjunct_dropped": 191,
}

# Additional dual-model (bittree) and clang runtime verification cases
EXTRA_MATRIX: tuple[tuple[str, str, int, str, list[str], str], ...] = (
    (
        "bug_initialized_empty_range_null_bittree",
        "bug_initialized_empty_range_null.c",
        183,
        "defect",
        ["-m", "bittree"],
        "pass",
    ),
    (
        "bug_initialized_empty_range_null_clang",
        "bug_initialized_empty_range_null.c",
        183,
        "defect",
        ["--gcc=clang"],
        "pass",
    ),
    (
        "ctrl_runtime_shadow_misaligned_bittree_ubsan",
        "bug_runtime_shadow_misaligned.c",
        190,
        "control",
        ["-m", "bittree", "-e", "-fsanitize=undefined -fsanitize-undefined-trap-on-error"],
        "pass",
    ),
    (
        "ctrl_runtime_shadow_misaligned_clang",
        "bug_runtime_shadow_misaligned.c",
        190,
        "control",
        ["--gcc=clang"],
        "pass",
    ),
)


def _header(src: Path, key: str) -> str:
    m = re.search(rf"^// {key}: *(.*)$", src.read_text(encoding="utf-8"), re.M)
    return m.group(1).strip() if m else ""


def _run_cmd(cmd: list[str], cwd: Path, timeout: int) -> tuple[int, str, bool]:
    try:
        proc = subprocess.run(
            cmd,
            cwd=str(cwd),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=timeout,
            check=False,
        )
        return proc.returncode, proc.stdout, False
    except subprocess.TimeoutExpired as exc:
        out = exc.stdout if isinstance(exc.stdout, str) else ""
        return 124, out + "\n[check_eacsl] TIMEOUT", True


def _run_one(
    case_id: str,
    src: Path,
    issue: int,
    role: str,
    extra: list[str],
    expected_acsl: str,
    work: Path,
) -> dict[str, Any]:
    work.mkdir(parents=True, exist_ok=True)
    shutil.copy(src, work / src.name)
    stem = case_id
    cmd = ["e-acsl-gcc", "-c", "-o", f"{stem}.frama.c", "-O", stem, *extra, src.name]
    rc_gen, gen_log, to_gen = _run_cmd(cmd, cwd=work, timeout=180)
    exe = work / f"{stem}.e-acsl"

    if to_gen:
        return {
            "id": case_id,
            "subsystem": "eacsl",
            "issue": issue,
            "role": role,
            "sound": False,
            "crash": False,
            "timeout": True,
            "detail": f"e-acsl-gcc timeout (rc={rc_gen})",
        }

    if not exe.exists():
        is_crash = ("Unexpected error" in gen_log) or ("Failure:" in gen_log) or ("Assert_failure" in gen_log)
        outcome = "crash" if is_crash else ("miscompile" if "fail to compile/link" in gen_log else "genfail")
        return {
            "id": case_id,
            "subsystem": "eacsl",
            "issue": issue,
            "role": role,
            "sound": False,
            "crash": is_crash or outcome == "miscompile",
            "timeout": False,
            "detail": f"outcome={outcome} gen_rc={rc_gen}",
        }

    rc_run, run_log, to_run = _run_cmd([str(exe)], cwd=work, timeout=30)
    if to_run:
        return {
            "id": case_id,
            "subsystem": "eacsl",
            "issue": issue,
            "role": role,
            "sound": False,
            "crash": False,
            "timeout": True,
            "detail": "runtime timeout",
        }

    if "runtime error:" in run_log:
        outcome = "ubsan"
    elif rc_run == 0:
        outcome = "fail" if "Assertion failed" in run_log else "pass"
    elif rc_run in (134, -6):
        outcome = "fail"
    elif rc_run in (132, 136, 139, -4, -8, -11):
        outcome = "ub"
    else:
        outcome = f"rc{rc_run}"

    sound = outcome == expected_acsl
    crash = outcome in ("ub", "ubsan") and role == "control"
    return {
        "id": case_id,
        "subsystem": "eacsl",
        "issue": issue,
        "role": role,
        "sound": sound,
        "crash": crash,
        "timeout": False,
        "detail": f"expected={expected_acsl} observed={outcome} run_rc={rc_run}",
    }


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        sys.stderr.write("Usage: check_eacsl.py <reproducers_dir> <out.json>\n")
        return 2
    repro_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()

    jobs: list[tuple[str, Path, int, str, list[str], str]] = []
    for src in sorted(repro_dir.glob("*.c")):
        defect = _header(src, "DEFECT")
        role_raw = _header(src, "ROLE")
        acsl = _header(src, "ACSL")
        extra_str = _header(src, "EXTRA")
        if not defect or not role_raw or not acsl:
            continue
        role = "defect" if role_raw == "bug" else "control"
        issue = ISSUES[defect]
        extra = shlex.split(extra_str) if extra_str else []
        jobs.append((src.stem, src, issue, role, extra, acsl))

    for cid, fname, issue, role, extra, acsl in EXTRA_MATRIX:
        jobs.append((cid, repro_dir / fname, issue, role, extra, acsl))

    workers = max(1, min(6, int(os.environ.get("V5_JOBS", "4"))))
    cases_by_id: dict[str, dict[str, Any]] = {}
    with tempfile.TemporaryDirectory(prefix="v5_eacsl_") as tmp_s:
        tmp = Path(tmp_s)
        with concurrent.futures.ThreadPoolExecutor(max_workers=workers) as pool:
            futs = {
                pool.submit(_run_one, cid, src, iss, role, extra, acsl, tmp / cid): cid
                for cid, src, iss, role, extra, acsl in jobs
            }
            for fut in concurrent.futures.as_completed(futs):
                res = fut.result()
                cases_by_id[res["id"]] = res

    ordered = [cases_by_id[cid] for cid, *_ in jobs]
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps({"cases": ordered}, indent=2) + "\n", encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
