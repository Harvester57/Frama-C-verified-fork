#!/usr/bin/env python3
"""Live reproducer and control checker for EacslExt_core (#254-#281).

Usage:
    check_eacsl_ext.py <reproducers_dir> <out.json>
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

# Additional dual-model (bittree) and clang runtime verification cases
EXTRA_MATRIX: tuple[tuple[str, str, int, str, list[str], str], ...] = (
    (
        "bug_contract_partial_count_clang",
        "bug_contract_partial_count.c",
        254,
        "defect",
        ["--gcc=clang"],
        "fail",
    ),
    (
        "bug_patricia_lookup_uninit_bittree_ubsan",
        "bug_patricia_lookup_uninit.c",
        274,
        "defect",
        ["-m", "bittree", "-e", "-O2 -fsanitize=undefined -fsanitize-undefined-trap-on-error"],
        "pass",
    ),
    (
        "ctrl_bittree_init_no_bounds_clang",
        "bug_bittree_init_no_bounds.c",
        275,
        "control",
        ["-m", "bittree", "--gcc=clang"],
        "fail",
    ),
    (
        "bug_libc_memcpy_init_bittree",
        "bug_libc_memcpy_init.c",
        278,
        "defect",
        ["-m", "bittree"],
        "fail",
    ),
    (
        "bug_libc_memcpy_init_clang",
        "bug_libc_memcpy_init.c",
        278,
        "defect",
        ["--gcc=clang"],
        "fail",
    ),
)


def _parse_header(src: Path) -> dict[str, str]:
    txt = src.read_text(encoding="utf-8")
    out: dict[str, str] = {}
    for key in ("DEFECT", "ROLE", "ISSUE", "FLAGS", "ACSL", "OBSERVED"):
        m = re.search(rf"^// {key}:\s*(.+?)\s*$", txt, re.M)
        if not m:
            raise ValueError(f"missing // {key}: header in {src}")
        out[key.lower()] = m.group(1)
    return out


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
        return 124, out + "\n[check_eacsl_ext] TIMEOUT", True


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
            "subsystem": "eacsl_ext",
            "issue": issue,
            "role": role,
            "sound": False,
            "crash": False,
            "timeout": True,
            "detail": f"e-acsl-gcc timeout (rc={rc_gen})",
        }

    unsupported_ind = (
        issue == 261
        and "Unable to extract executable code from inductive definition" in gen_log
        and "Ignoring annotation" in gen_log
    )

    if not exe.exists():
        is_crash = ("Unexpected error" in gen_log) or ("Failure:" in gen_log) or ("Assert_failure" in gen_log)
        outcome = "crash" if is_crash else ("miscompile" if "fail to compile/link" in gen_log else "genfail")
        return {
            "id": case_id,
            "subsystem": "eacsl_ext",
            "issue": issue,
            "role": role,
            "sound": unsupported_ind,
            "crash": (is_crash or outcome == "miscompile") and not unsupported_ind,
            "timeout": False,
            "detail": f"outcome={outcome} gen_rc={rc_gen} unsupported_ind={unsupported_ind}",
        }

    rc_run, run_log, to_run = _run_cmd([str(exe)], cwd=work, timeout=30)
    if to_run:
        return {
            "id": case_id,
            "subsystem": "eacsl_ext",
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
        outcome = "fail" if ("Assertion failed" in run_log or "Format error" in run_log) else "pass"
    elif rc_run in (134, -6):
        outcome = "fail"
    elif rc_run in (132, 136, 139, -4, -8, -11):
        outcome = "ub"
    else:
        outcome = f"rc{rc_run}"

    sound = (outcome == expected_acsl) or unsupported_ind
    crash = outcome in ("ub", "ubsan") and role == "control"
    return {
        "id": case_id,
        "subsystem": "eacsl_ext",
        "issue": issue,
        "role": role,
        "sound": sound,
        "crash": crash,
        "timeout": False,
        "detail": (
            f"expected={expected_acsl} observed={outcome} run_rc={rc_run}"
            + (" (soundly_ignored_div_inductive)" if unsupported_ind else "")
        ),
    }


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        sys.stderr.write("Usage: check_eacsl_ext.py <reproducers_dir> <out.json>\n")
        return 2
    repro_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()

    jobs: list[tuple[str, Path, int, str, list[str], str]] = []
    for src in sorted(repro_dir.glob("*.c")):
        hdr = _parse_header(src)
        role = "defect" if hdr["role"] == "bug" else "control"
        issue = int(hdr["issue"])
        extra = [] if hdr["flags"] == "none" else shlex.split(hdr["flags"])
        jobs.append((src.stem, src, issue, role, extra, hdr["acsl"]))

    for cid, fname, issue, role, extra, acsl in EXTRA_MATRIX:
        jobs.append((cid, repro_dir / fname, issue, role, extra, acsl))

    workers = max(1, min(6, int(os.environ.get("V5_JOBS", "4"))))
    cases_by_id: dict[str, dict[str, Any]] = {}
    with tempfile.TemporaryDirectory(prefix="v5_eacsl_ext_") as tmp_s:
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
