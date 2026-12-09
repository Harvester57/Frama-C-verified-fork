#!/usr/bin/env python3
"""Offline verifier for Unified Drop-In v4 From/PDG/Slicing/Sparecode/Impact/Scope
(20 live defects FPS-01..FPS-20 / GitHub #311..#330 + 20 paired controls).

Usage:
    python3 check_fps.py <repro_dir> <out.json>
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any, Callable


TIMEOUT_SEC = 120


def run_cmd(
    cmd: list[str],
    cwd: Path,
    extra_env: dict[str, str] | None = None,
) -> tuple[int, bool, str]:
    env = os.environ.copy()
    if extra_env:
        env.update(extra_env)
    try:
        proc = subprocess.run(
            cmd,
            cwd=str(cwd),
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=TIMEOUT_SEC,
        )
        return proc.returncode, False, proc.stdout
    except subprocess.TimeoutExpired as exc:
        out = exc.stdout if isinstance(exc.stdout, str) else ""
        return 124, True, out


def is_crash(rc: int, out: str) -> bool:
    if rc < 0 or rc in (125, 134, 139):
        return True
    crash_markers = (
        "Fatal error: exception",
        "Unexpected error (",
        "Assert_failure",
        "FPS11_CRASH=",
        "Stack_overflow",
    )
    return any(m in out for m in crash_markers)


def compile_probe(repro_dir: Path, build_dir: Path) -> Path:
    probe_src = repro_dir / "fps_probe.ml"
    dst_src = build_dir / "fps_probe.ml"
    shutil.copy2(probe_src, dst_src)
    cmxs = build_dir / "fps_probe.cmxs"
    cmd = [
        "ocamlfind",
        "ocamlopt",
        "-package",
        "str,frama-c.kernel,frama-c-eva.core,frama-c-from.core,"
        "frama-c-pdg.core,frama-c-slicing.core,frama-c-impact.core,"
        "frama-c-scope.core",
        "-w",
        "-a",
        "-shared",
        str(dst_src),
        "-o",
        str(cmxs),
    ]
    rc, timed_out, out = run_cmd(cmd, build_dir)
    if rc != 0 or timed_out or not cmxs.is_file():
        raise RuntimeError(
            f"failed to compile fps_probe.ml (rc={rc}, timeout={timed_out}):\n{out}"
        )
    return cmxs


def extract_section(out: str, marker: str) -> str:
    idx = out.find(marker)
    return out[idx:] if idx >= 0 else ""


def tail_summary(out: str, max_lines: int = 8) -> str:
    lines = [ln.strip() for ln in out.splitlines() if ln.strip()]
    return " | ".join(lines[-max_lines:])


def make_case(
    case_id: str,
    issue: int,
    role: str,
    runs: list[tuple[list[str], dict[str, str] | None, Callable[[int, str], bool]]],
    repro_dir: Path,
) -> dict[str, Any]:
    all_sound = True
    any_crash = False
    any_timeout = False
    last_rc = 0
    observed_parts: list[str] = []

    for cmd, env, pred in runs:
        rc, timed_out, out = run_cmd(cmd, repro_dir, env)
        last_rc = rc
        crashed = is_crash(rc, out)
        any_crash = any_crash or crashed
        any_timeout = any_timeout or timed_out
        ok = (not timed_out) and (not crashed) and pred(rc, out)
        all_sound = all_sound and ok
        observed_parts.append(tail_summary(out))

    return {
        "id": case_id,
        "subsystem": "fps",
        "issue": issue,
        "role": role,
        "exit": last_rc,
        "crash": any_crash,
        "timeout": any_timeout,
        "observed": " ;; ".join(observed_parts),
        "sound": all_sound,
    }


def build_cases(repro_dir: Path, probe_cmxs: Path) -> list[dict[str, Any]]:
    p = str(probe_cmxs)

    def fps03_sound(rc: int, out: str) -> bool:
        if rc != 0:
            return False
        sec = extract_section(out, "Function main:")
        return ("g FROM c; x; y" in sec) or ("ANYTHING" in sec)

    def fps05_defect_sound(rc: int, out: str) -> bool:
        if rc != 0:
            return False
        sec = extract_section(out, "entry point:")
        return (
            "\\result FROM" in sec
            and "p1" not in sec
            and "q2" not in sec
            and "c" in sec
            and "a" in sec
            and "b" in sec
        )

    def fps05_ctl_sound(rc: int, out: str) -> bool:
        if rc != 0:
            return False
        sec = extract_section(out, "entry point:")
        return "\\result FROM a" in sec and "p1" not in sec

    specs: list[
        tuple[
            str,
            int,
            str,
            list[tuple[list[str], dict[str, str] | None, Callable[[int, str], bool]]],
        ]
    ] = [
        # FPS-01 (#311)
        (
            "FPS-01",
            311,
            "defect",
            [
                (
                    ["frama-c", "bug_fps01.c", "-main", "f", "-deps"],
                    None,
                    lambda rc, out: rc == 0
                    and "\\result FROM x" in out
                    and "\\result FROM \\nothing" not in out,
                )
            ],
        ),
        (
            "FPS-01-ctl",
            311,
            "control",
            [
                (
                    ["frama-c", "ctl_fps01.c", "-main", "f", "-deps"],
                    None,
                    lambda rc, out: rc == 0 and "\\result FROM x" in out,
                )
            ],
        ),
        # FPS-02 (#312)
        (
            "FPS-02",
            312,
            "defect",
            [
                (
                    ["frama-c", "bug_fps02.c", "-deps"],
                    None,
                    lambda rc, out: rc == 0 and "\\result FROM a; b" in out,
                )
            ],
        ),
        (
            "FPS-02-ctl",
            312,
            "control",
            [
                (
                    ["frama-c", "ctl_fps02.c", "-deps"],
                    None,
                    lambda rc, out: rc == 0 and "\\result FROM a; b" in out,
                )
            ],
        ),
        # FPS-03 (#313)
        (
            "FPS-03",
            313,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps03.c",
                        "-eva-unroll-recursive-calls",
                        "2",
                        "-deps",
                    ],
                    None,
                    fps03_sound,
                )
            ],
        ),
        (
            "FPS-03-ctl",
            313,
            "control",
            [
                (
                    ["frama-c", "ctl_fps03.c", "-deps"],
                    None,
                    lambda rc, out: rc == 0 and "g FROM c; x; y" in out,
                )
            ],
        ),
        # FPS-04 (#314)
        (
            "FPS-04",
            314,
            "defect",
            [
                (
                    ["frama-c", "bug_fps04.c", "-deps"],
                    None,
                    lambda rc, out: rc == 0
                    and "\\result FROM reg" in out
                    and "\\result FROM \\nothing" not in out,
                )
            ],
        ),
        (
            "FPS-04-ctl",
            314,
            "control",
            [
                (
                    ["frama-c", "ctl_fps04.c", "-deps"],
                    None,
                    lambda rc, out: rc == 0 and "\\result FROM reg" in out,
                )
            ],
        ),
        # FPS-05 (#315)
        (
            "FPS-05",
            315,
            "defect",
            [
                (
                    ["frama-c", "bug_fps05.c", "-calldeps"],
                    None,
                    fps05_defect_sound,
                )
            ],
        ),
        (
            "FPS-05-ctl",
            315,
            "control",
            [
                (
                    ["frama-c", "ctl_fps05.c", "-calldeps"],
                    None,
                    fps05_ctl_sound,
                )
            ],
        ),
        # FPS-06 (#316)
        (
            "FPS-06",
            316,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps06.c",
                        "-main",
                        "f",
                        "-slice-return",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "y = 1;" in out
                    and ("if (cond)" in out or "if (! cond)" in out),
                )
            ],
        ),
        (
            "FPS-06-ctl",
            316,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps06.c",
                        "-main",
                        "f",
                        "-slice-return",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and ("if (cond)" in out or "if (! cond)" in out),
                )
            ],
        ),
        # FPS-07 (#317)
        (
            "FPS-07",
            317,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps07.c",
                        "-slice-return",
                        "main",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and ("= {1}" in out or "= { 1 }" in out),
                )
            ],
        ),
        (
            "FPS-07-ctl",
            317,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps07.c",
                        "-slice-return",
                        "main",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "a[1] = 0;" in out,
                )
            ],
        ),
        # FPS-08 (#318)
        (
            "FPS-08",
            318,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps08.c",
                        "-main",
                        "caller",
                        "-slice-assert",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "(*p)();" in out
                    and "void (*p)(void)" in out,
                )
            ],
        ),
        (
            "FPS-08-ctl",
            318,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps08.c",
                        "-main",
                        "caller",
                        "-slice-assert",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "f_slice_1();" in out,
                )
            ],
        ),
        # FPS-09 (#319)
        (
            "FPS-09",
            319,
            "defect",
            [
                (
                    ["frama-c", "bug_fps09.c", "-pdg", "-fct-pdg", "ext"],
                    None,
                    lambda rc, out: rc == 0
                    and "Out(g)" in out
                    and "In(g)" in out,
                )
            ],
        ),
        (
            "FPS-09-ctl",
            319,
            "control",
            [
                (
                    ["frama-c", "ctl_fps09.c", "-pdg", "-fct-pdg", "ext"],
                    None,
                    lambda rc, out: rc == 0 and "In(g)" in out,
                )
            ],
        ),
        # FPS-10 (#320)
        (
            "FPS-10",
            320,
            "defect",
            [
                (
                    ["frama-c", "bug_fps10.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS10_block_after"},
                    lambda rc, out: rc == 0
                    and "FPS10_SAW_INNER_WRITE=true" in out,
                )
            ],
        ),
        (
            "FPS-10-ctl",
            320,
            "control",
            [
                (
                    ["frama-c", "ctl_fps10.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS10_block_after_ctl"},
                    lambda rc, out: rc == 0
                    and "FPS10_SAW_INNER_WRITE=true" in out,
                )
            ],
        ),
        # FPS-11 (#321)
        (
            "FPS-11",
            321,
            "defect",
            [
                (
                    ["frama-c", "bug_fps11.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS11_merge_slices"},
                    lambda rc, out: rc == 0
                    and "FPS11_MERGE_OK=true" in out
                    and "FPS11_CRASH=" not in out,
                )
            ],
        ),
        (
            "FPS-11-ctl",
            321,
            "control",
            [
                (
                    ["frama-c", "ctl_fps11.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS11_merge_slices"},
                    lambda rc, out: rc == 0 and "FPS11_MERGE_OK=true" in out,
                )
            ],
        ),
        # FPS-12 (#322)
        (
            "FPS-12",
            322,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps12.c",
                        "-sparecode-analysis",
                        "-then-last",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "int f(int a, int b)" in out
                    and "int f(int a)" not in out,
                )
            ],
        ),
        (
            "FPS-12-ctl",
            322,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps12.c",
                        "-sparecode-analysis",
                        "-then-last",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "int f(int a, int b)" in out,
                )
            ],
        ),
        # FPS-13 (#323)
        (
            "FPS-13",
            323,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps13.c",
                        "-no-unicode",
                        "-sparecode-analysis",
                        "-sparecode-no-annot",
                        "-then-last",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and not ("assert x == 5;" in out and "x = 5;" not in out),
                )
            ],
        ),
        (
            "FPS-13-ctl",
            323,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps13.c",
                        "-no-unicode",
                        "-sparecode-analysis",
                        "-then-last",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "x = 5;" in out
                    and "assert x == 5;" in out,
                )
            ],
        ),
        # FPS-14 (#324)
        (
            "FPS-14",
            324,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps14.c",
                        "-no-unicode",
                        "-no-slice-callers",
                        "-slice-return",
                        "main",
                        "-slice-assert",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "assert g == 42;" in out
                    and "g = 42;" in out,
                )
            ],
        ),
        (
            "FPS-14-ctl",
            324,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps14.c",
                        "-no-unicode",
                        "-no-slice-callers",
                        "-slice-return",
                        "main",
                        "-slice-assert",
                        "f",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "g = 42;" in out
                    and "assert g == 42;" in out,
                )
            ],
        ),
        # FPS-15 (#325)
        (
            "FPS-15",
            325,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps15.c",
                        "-slice-rd",
                        "x",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "x = 42;" in out,
                ),
                (
                    ["frama-c", "bug_fps15.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS15_api_swap"},
                    lambda rc, out: rc == 0
                    and "FPS15_DATA=(true,false) FPS15_ADDR=(false,true) FPS15_SWAPPED=false"
                    in out,
                ),
            ],
        ),
        (
            "FPS-15-ctl",
            325,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps15.c",
                        "-slice-rd",
                        "x",
                        "-then-on",
                        "Slicing export",
                        "-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "x = 42;" in out,
                )
            ],
        ),
        # FPS-16 (#326)
        (
            "FPS-16",
            326,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps16.c",
                        "-impact-annot",
                        "main",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "G = 1;" in out,
                )
            ],
        ),
        (
            "FPS-16-ctl",
            326,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps16.c",
                        "-impact-annot",
                        "main",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "G = 1;" in out,
                )
            ],
        ),
        # FPS-17 (#327)
        (
            "FPS-17",
            327,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps17.c",
                        "-impact-annot",
                        "main",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "x = G;" in out,
                )
            ],
        ),
        (
            "FPS-17-ctl",
            327,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps17.c",
                        "-impact-annot",
                        "main",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "x = v;" in out,
                )
            ],
        ),
        # FPS-18 (#328)
        (
            "FPS-18",
            328,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps18.c",
                        "-impact-annot",
                        "leaf",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "ua = s.a;" in out
                    and "ub = s.b;" in out,
                )
            ],
        ),
        (
            "FPS-18-ctl",
            328,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps18.c",
                        "-impact-annot",
                        "leaf",
                        "-impact-print",
                    ],
                    None,
                    lambda rc, out: rc == 0 and "ua = s.a;" in out,
                )
            ],
        ),
        # FPS-19 (#329)
        (
            "FPS-19",
            329,
            "defect",
            [
                (
                    [
                        "frama-c",
                        "bug_fps19.c",
                        "-eva",
                        "-eva-partition-path",
                        "2",
                        "-eva-remove-redundant-alarms",
                        "-report",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "3 Completely validated" not in out
                    and "Locally validated" not in out,
                ),
                (
                    [
                        "frama-c",
                        "bug_fps19_asm.c",
                        "-eva",
                        "-eva-remove-redundant-alarms",
                        "-report",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "Locally validated" not in out
                    and "2 Completely validated" not in out,
                ),
            ],
        ),
        (
            "FPS-19-ctl",
            329,
            "control",
            [
                (
                    [
                        "frama-c",
                        "ctl_fps19.c",
                        "-eva",
                        "-eva-remove-redundant-alarms",
                        "-report",
                    ],
                    None,
                    lambda rc, out: rc == 0
                    and "Locally validated" not in out
                    and "2 Completely validated" not in out,
                )
            ],
        ),
        # FPS-20 (#330)
        (
            "FPS-20",
            330,
            "defect",
            [
                (
                    ["frama-c", "bug_fps20.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS20_zones_compound"},
                    lambda rc, out: rc == 0
                    and "FPS20_ZONES_HAS_X=true" in out,
                ),
                (
                    ["frama-c", "bug_fps20_bw.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS20_bw_scope"},
                    lambda rc, out: rc == 0
                    and "FPS20_BW_SWALLOWED=false" in out,
                ),
            ],
        ),
        (
            "FPS-20-ctl",
            330,
            "control",
            [
                (
                    ["frama-c", "ctl_fps20.c", "-load-module", p],
                    {"FPS_PROBE_MODE": "FPS20_zones_compound_ctl"},
                    lambda rc, out: rc == 0
                    and "FPS20_ZONES_HAS_X=true" in out,
                )
            ],
        ),
    ]

    return [
        make_case(cid, issue, role, runs, repro_dir)
        for cid, issue, role, runs in specs
    ]


def main() -> int:
    if len(sys.argv) != 3:
        sys.stderr.write("usage: check_fps.py <repro_dir> <out.json>\n")
        return 2
    repro_dir = Path(sys.argv[1]).resolve()
    out_path = Path(sys.argv[2]).resolve()

    with tempfile.TemporaryDirectory(prefix="fps_probe_") as td:
        probe_cmxs = compile_probe(repro_dir, Path(td))
        cases = build_cases(repro_dir, probe_cmxs)

    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(
        json.dumps({"cases": cases}, indent=2) + "\n", encoding="utf-8"
    )
    defects = [c for c in cases if c["role"] == "defect"]
    controls = [c for c in cases if c["role"] == "control"]
    d_ok = sum(1 for c in defects if c["sound"])
    c_ok = sum(1 for c in controls if c["sound"])
    print(
        f"[check_fps] defects sound: {d_ok}/{len(defects)}, "
        f"controls sound: {c_ok}/{len(controls)}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
