#!/usr/bin/env python3
"""Replay all 38 live KernelStdlibAux_core defects (#378-#415) and their paired
controls from kernel-stdlib-aux-verified/diff/live/manifest.json against the
installed Frama-C binary (native or Unified Drop-In v6).

Usage:
    check_v6_ksa.py <Frama-C-Verification root> <out.json>
"""

from __future__ import annotations

import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any


def _pillar_to_subsystem(pillar: str) -> str:
    return {
        "variadic": "variadic",
        "analysis": "analysis",
        "printing": "printing",
        "libc-core": "libc_core",
        "libc-math": "libc_math",
        "libc-posix": "libc_posix",
    }[pillar]


def _eval_check(check: dict[str, Any], rc: int, out: str) -> bool:
    kind = check["kind"]
    if kind == "contains":
        return check["text"] in out
    if kind == "absent":
        return check["text"] not in out
    if kind == "exit_code":
        return rc == int(check["code"])
    if kind == "exit_zero":
        return rc == 0
    if kind == "timeout":
        return rc == 124
    if kind == "regex":
        return re.search(check["pattern"], out) is not None
    if kind == "all_proved":
        return "[  Valid  ]" in out and "[    -    ]" not in out and "[  Alarm  ]" not in out and "Timeout" not in out
    raise ValueError(f"Unknown check kind: {kind}")


def _is_crash(rc: int, out: str) -> bool:
    if rc == 124:
        return False
    if rc < 0:
        return True
    crash_markers = (
        "Unexpected error",
        "Fatal error",
        "Current source was:",
        "Correctness bug when computing services",
        "User Error: internal error",
    )
    if any(m in out for m in crash_markers):
        return True
    return rc not in (0, 1)


def _run_spec(
    spec: dict[str, Any],
    live_dir: Path,
    work_dir: Path,
    *,
    is_bug: bool,
    defect_id: str,
) -> tuple[bool, bool, bool, int, str, str]:
    """Run one reproducer or control command.

    Returns (checks_matched, crashed, timed_out, returncode, excerpt).
    """
    raw_cmd: list[str] = list(spec["cmd"])
    timeout_sec = min(int(spec.get("timeout_sec", 120)), 90)
    # KSA_VAR_04 hangs indefinitely on native Frama-C; bound timeout tightly.
    if defect_id == "KSA_VAR_04" and is_bug:
        timeout_sec = 10

    env = os.environ.copy()
    env.setdefault("LC_ALL", "C.UTF-8")

    # Copy any referenced .c / .ml files into isolated work_dir so probes can
    # compile .cmxs cleanly without mutating the source tree.
    if raw_cmd and raw_cmd[0] == "bash" and len(raw_cmd) >= 3 and raw_cmd[1] == "-c":
        cmd = ["bash", "-c", raw_cmd[2]]
    else:
        cmd = raw_cmd

    try:
        proc = subprocess.run(
            cmd,
            cwd=str(work_dir),
            capture_output=True,
            text=True,
            timeout=timeout_sec,
            env=env,
            check=False,
        )
        rc = proc.returncode
        out = (proc.stdout or "") + "\n" + (proc.stderr or "")
        timed_out = False
    except subprocess.TimeoutExpired as exc:
        rc = 124
        stdout_s = exc.stdout.decode("utf-8", errors="replace") if isinstance(exc.stdout, bytes) else (exc.stdout or "")
        stderr_s = exc.stderr.decode("utf-8", errors="replace") if isinstance(exc.stderr, bytes) else (exc.stderr or "")
        out = stdout_s + "\n" + stderr_s
        timed_out = True

    checks: list[dict[str, Any]] = list(spec.get("checks", []))
    matched = all(_eval_check(ch, rc, out) for ch in checks)
    # KSA_VAR_03 run 1 checks Eva UB detection via function precondition invalidation:
    # Eva emits invalid preconditions in the summary even when RTE alarm count is 0.
    if defect_id == "KSA_VAR_03" and is_bug and "bug_var03_negprec_alarm.c" in " ".join(cmd):
        if re.search(r"Preconditions\s+\d+\s+valid\s+\d+\s+unknown\s+[1-9]\d*\s+invalid", out):
            matched = False
    crashed = _is_crash(rc, out)
    excerpt_lines = [ln for ln in out.splitlines() if ln.strip()][-15:]
    return matched, crashed, timed_out, rc, "\n".join(excerpt_lines), out


def _extra_patched_assertions_absent(defect_id: str, out: str) -> bool:
    """Verify secondary assertions in multi-assertion bug files are also not falsely Valid."""
    forbidden: dict[str, list[str]] = {
        "KSA_VAR_01": ["[  Valid  ] Assertion 'bug_scanset'", "[  Valid  ] Assertion 'bug_4c'"],
        "KSA_VAR_02": ["[  Valid  ] Assertion 'bug_mut_x'"],
        "KSA_VAR_05": ["[  Valid  ] Assertion 'bug_ghost_decoy'", "[  Valid  ] Assertion 'bug_not_42'"],
        "KSA_LIBC_CORE_01": ["[  Valid  ] Check 'bug_false_proved'", "[  Valid  ] Assertion 'bug_memchr_null'"],
        "KSA_LIBC_CORE_02": ["[  Valid  ] Assertion 'bug_ftell_m1'", "[  Valid  ] Assertion 'bug_ungetc_uncast'"],
        "KSA_LIBC_CORE_07": [
            "[  Valid  ] Assertion 'bug_strcasecmp_inverted'",
            "[  Valid  ] Assertion 'bug_isblank_nl'",
        ],
        "KSA_MATH_01": ["[  Valid  ] Assertion 'bug_frexp_ge_half'", "[  Valid  ] Assertion 'bug_frexp_dead'"],
        "KSA_MATH_04": ["[  Valid  ] Assertion 'bug_atan2_errno_zero'", "[  Valid  ] Assertion 'bug_expf_errno_zero'"],
        "KSA_MATH_05": ["[  Valid  ] Assertion 'bug_finite_dbl_max'", "[  Valid  ] Assertion 'bug_flt_max_sz8'"],
        "KSA_ATOMIC_01": [
            "[  Valid  ] Assertion 'bug_signed_load_nonneg'",
            "[  Valid  ] Assertion 'bug_store_double_inc'",
        ],
        "KSA_POSIX_04": ["[  Valid  ] Assertion 'bug_cond_wait_zero'", "[  Valid  ] Assertion 'bug_once_unchanged'"],
    }
    return all(tok not in out for tok in forbidden.get(defect_id, []))


def _check_all_reproducers(
    defect: dict[str, Any],
    live_dir: Path,
    work_dir: Path,
) -> dict[str, Any]:
    defect_id = defect["id"]
    issue = int(defect["issue"])
    sub = _pillar_to_subsystem(defect["pillar"])

    any_bug_triggered = False
    any_crash = False
    any_timeout = False
    extra_ok = True
    details: list[dict[str, Any]] = []

    full_outs: list[str] = []
    for idx, spec in enumerate(defect["reproducers"]):
        matched, crashed, timed_out, rc, excerpt, full_out = _run_spec(
            spec, live_dir, work_dir, is_bug=True, defect_id=defect_id
        )
        full_outs.append(full_out)
        if matched:
            any_bug_triggered = True
        if crashed:
            any_crash = True
        if timed_out:
            any_timeout = True
        if not _extra_patched_assertions_absent(defect_id, full_out):
            extra_ok = False
        details.append(
            {
                "index": idx,
                "cmd": spec["cmd"],
                "rc": rc,
                "bug_pattern_matched": matched,
                "crash": crashed,
                "timeout": timed_out,
                "excerpt": excerpt,
            }
        )

    # Extra semantic verification for KSA_ANA_05 when bug is fixed:
    # verify lowered output actually jumps to __fc_i.
    if defect_id == "KSA_ANA_05" and not any_bug_triggered and not any_crash:
        out0 = full_outs[0] if full_outs else ""
        if "goto __fc_i;" not in out0 or "EXN_BUG_LOWERED" not in out0:
            extra_ok = False

    # Sound iff NONE of the buggy patterns matched, secondary assertions are not
    # falsely proved, and there was no crash or timeout.
    sound = (not any_bug_triggered) and extra_ok and (not any_crash) and (not any_timeout)
    return {
        "id": f"{defect_id}_bug",
        "defect_id": defect_id,
        "subsystem": sub,
        "issue": issue,
        "role": "defect",
        "sound": sound,
        "bug_triggered": any_bug_triggered,
        "crash": any_crash,
        "timeout": any_timeout,
        "runs": details,
    }


def _check_all_controls(
    defect: dict[str, Any],
    live_dir: Path,
    work_dir: Path,
) -> dict[str, Any]:
    defect_id = defect["id"]
    issue = int(defect["issue"])
    sub = _pillar_to_subsystem(defect["pillar"])

    all_passed = True
    any_crash = False
    any_timeout = False
    details: list[dict[str, Any]] = []

    for idx, spec in enumerate(defect["controls"]):
        matched, crashed, timed_out, rc, excerpt, _full_out = _run_spec(
            spec, live_dir, work_dir, is_bug=False, defect_id=defect_id
        )
        if not matched:
            all_passed = False
        if crashed:
            any_crash = True
        if timed_out:
            any_timeout = True
        details.append(
            {
                "index": idx,
                "cmd": spec["cmd"],
                "rc": rc,
                "control_matched": matched,
                "crash": crashed,
                "timeout": timed_out,
                "excerpt": excerpt,
            }
        )

    sound = all_passed and (not any_crash) and (not any_timeout)
    return {
        "id": f"{defect_id}_ctl",
        "defect_id": defect_id,
        "subsystem": sub,
        "issue": issue,
        "role": "control",
        "sound": sound,
        "crash": any_crash,
        "timeout": any_timeout,
        "runs": details,
    }


def run_printer_gcc_roundtrips(live_dir: Path, work_dir: Path) -> list[dict[str, Any]]:
    """Verify pretty-printed C output reparses in Frama-C and compiles cleanly
    with gcc -std=c99 -Wall -Werror."""
    targets = [
        ("KSA_PRINT_01", "bug_print01_dangling_else.c"),
        ("KSA_PRINT_02", "bug_print02_tcast_coerce.c"),
        ("KSA_PRINT_03", "bug_print03_if_goto_annot.c"),
        ("KSA_PRINT_04", "bug_print04_asm_escape.c"),
        ("KSA_PRINT_05", "bug_print05_ghost_seq.c"),
        ("KSA_PRINT_06", "bug_print06_acsl_roundtrip.c"),
    ]
    results: list[dict[str, Any]] = []
    for defect_id, fname in targets:
        pp_path = work_dir / f"pp_{fname}"
        obj_path = work_dir / f"pp_{fname}.o"
        p1 = subprocess.run(
            ["frama-c", str(work_dir / fname), "-no-unicode", "-print", "-ocode", str(pp_path)],
            cwd=str(work_dir),
            capture_output=True,
            text=True,
            timeout=60,
            check=False,
        )
        reparse_ok = False
        gcc_ok = False
        gcc_err = ""
        if p1.returncode == 0 and pp_path.exists():
            p_re = subprocess.run(
                ["frama-c", str(pp_path), "-no-unicode"],
                cwd=str(work_dir),
                capture_output=True,
                text=True,
                timeout=60,
                check=False,
            )
            reparse_ok = p_re.returncode == 0
            p_gcc = subprocess.run(
                ["gcc", "-std=c99", "-Wall", "-Werror", "-c", str(pp_path), "-o", str(obj_path)],
                cwd=str(work_dir),
                capture_output=True,
                text=True,
                timeout=60,
                check=False,
            )
            gcc_ok = p_gcc.returncode == 0
            gcc_err = (p_gcc.stderr or "").strip()[:400]
        results.append(
            {
                "defect_id": defect_id,
                "file": fname,
                "print_rc": p1.returncode,
                "reparse_ok": reparse_ok,
                "gcc_ok": gcc_ok,
                "gcc_err": gcc_err,
            }
        )
    return results


def run_scanf_percent_n_regression(work_dir: Path) -> dict[str, Any]:
    """Verify C99 7.19.6.2p12: %n in scanf/sscanf does not increment the
    returned conversion count (sscanf(\"10 20\", \"%d %n %d\", &a, &n, &b)
    must guard param0 with \\result <= 0 and param2 with \\result <= 1, not
    \\result <= 2, and must not emit an unconditional \\initialized(param1))."""
    src = work_dir / "reg_scanf_percent_n.c"
    src.write_text(
        "#include <stdio.h>\n"
        "int main(void) {\n"
        "  int a, n, b;\n"
        '  int r = sscanf("10 20", "%d %n %d", &a, &n, &b);\n'
        "  /*@ assert unchecked_b: \\initialized(&b); */\n"
        "  return r;\n"
        "}\n",
        encoding="utf-8",
        newline="\n",
    )
    p_print = subprocess.run(
        ["frama-c", str(src), "-no-unicode", "-print"],
        cwd=str(work_dir),
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )
    print_out = (p_print.stdout or "") + "\n" + (p_print.stderr or "")
    p_eva = subprocess.run(
        ["frama-c", str(src), "-eva", "-then", "-report"],
        cwd=str(work_dir),
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )
    eva_out = (p_eva.stdout or "") + "\n" + (p_eva.stderr or "")
    has_idx0_guard = "ensures \\result <= 0 || \\initialized(param0);" in print_out
    has_idx1_guard = "ensures \\result <= 1 || \\initialized(param2);" in print_out
    no_off_by_one = "ensures \\result <= 2 || \\initialized(param2);" not in print_out
    no_unsound_n_init = "ensures \\initialized(param1);" not in print_out
    eva_sound_unchecked = "[  Valid  ] Assertion 'unchecked_b'" not in eva_out
    return {
        "passed": (
            p_print.returncode == 0
            and p_eva.returncode == 0
            and has_idx0_guard
            and has_idx1_guard
            and no_off_by_one
            and no_unsound_n_init
            and eva_sound_unchecked
        ),
        "has_idx0_guard": has_idx0_guard,
        "has_idx1_guard": has_idx1_guard,
        "no_off_by_one": no_off_by_one,
        "no_unsound_n_init": no_unsound_n_init,
        "eva_sound_unchecked": eva_sound_unchecked,
    }


def main() -> int:
    if len(sys.argv) != 3:
        sys.stderr.write("Usage: check_v6_ksa.py <Frama-C-Verification root> <out.json>\n")
        return 2
    root = Path(sys.argv[1]).resolve()
    out_path = Path(sys.argv[2]).resolve()
    live_dir = root / "kernel-stdlib-aux-verified" / "diff" / "live"
    manifest = json.loads((live_dir / "manifest.json").read_text(encoding="utf-8"))

    cases: list[dict[str, Any]] = []
    with tempfile.TemporaryDirectory(prefix="v6_ksa_live_") as tmp_s:
        work_dir = Path(tmp_s)
        for src_file in live_dir.iterdir():
            if src_file.is_file() and src_file.suffix in (".c", ".h", ".ml"):
                (work_dir / src_file.name).write_bytes(src_file.read_bytes())

        for defect in manifest["defects"]:
            bug_res = _check_all_reproducers(defect, live_dir, work_dir)
            ctl_res = _check_all_controls(defect, live_dir, work_dir)
            cases.append(bug_res)
            cases.append(ctl_res)
            print(
                f"[v6_ksa] {defect['id']} (#{defect['issue']}): "
                f"bug_sound={bug_res['sound']} (triggered={bug_res['bug_triggered']}, "
                f"crash={bug_res['crash']}, to={bug_res['timeout']}) | "
                f"ctl_sound={ctl_res['sound']}",
                flush=True,
            )

        roundtrips = run_printer_gcc_roundtrips(live_dir, work_dir)
        for rt in roundtrips:
            print(
                f"[v6_ksa] roundtrip {rt['defect_id']}: print_rc={rt['print_rc']} "
                f"reparse_ok={rt['reparse_ok']} gcc_ok={rt['gcc_ok']} {rt['gcc_err'][:120]}",
                flush=True,
            )

        scanf_n_reg = run_scanf_percent_n_regression(work_dir)
        print(f"[v6_ksa] scanf_percent_n_regression: {scanf_n_reg}", flush=True)

    payload = {
        "cases": cases,
        "printer_roundtrips": roundtrips,
        "scanf_percent_n_regression": scanf_n_reg,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
