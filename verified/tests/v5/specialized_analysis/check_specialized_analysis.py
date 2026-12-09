#!/usr/bin/env python3
"""Live reproducer and control checker for SpecializedPlugins_core Part 2:
Inout (#359-#362), Callgraph (#363-#364), Loop Analysis (#365-#368),
Nonterm (#369-#370), Volatile (#371-#372), Security Slicing (#373-#374),
and Constant Propagation (#375-#377).

Usage:
    check_specialized_analysis.py <reproducers_dir> <out.json>
"""

from __future__ import annotations

import concurrent.futures
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from collections.abc import Callable
from pathlib import Path
from typing import Any

DEFAULT_TIMEOUT = 30
HANG_TIMEOUT = 5


def _run_cmd(
    cmd: list[str],
    cwd: Path,
    timeout: int = DEFAULT_TIMEOUT,
    env_extra: dict[str, str] | None = None,
) -> tuple[int | None, str, str, bool]:
    env = os.environ.copy()
    if env_extra:
        env.update(env_extra)
    try:
        proc = subprocess.run(
            cmd,
            cwd=str(cwd),
            env=env,
            capture_output=True,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=timeout,
            check=False,
        )
        return proc.returncode, proc.stdout, proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        out = exc.stdout.decode("utf-8", errors="replace") if isinstance(exc.stdout, bytes) else (exc.stdout or "")
        err = exc.stderr.decode("utf-8", errors="replace") if isinstance(exc.stderr, bytes) else (exc.stderr or "")
        return None, out, err, True


def _compile_and_run(c_file: Path, work: Path, exe_name: str) -> int:
    exe = work / exe_name
    rc, out, err, to = _run_cmd(["gcc", "-O0", str(c_file), "-o", str(exe)], work)
    if to or rc != 0:
        raise RuntimeError(f"gcc failed on {c_file.name}: {err or out}")
    rc2, _, _, to2 = _run_cmd([str(exe)], work)
    if to2 or rc2 is None:
        raise RuntimeError(f"exe {exe_name} timed out")
    return rc2


def _compile_probe(live_dir: Path, build_dir: Path) -> Path:
    probe_ml = live_dir / "partb_probe.ml"
    probe_copy = build_dir / "partb_probe.ml"
    shutil.copy2(probe_ml, probe_copy)
    cmxs = build_dir / "partb_probe.cmxs"
    rc, out, err, to = _run_cmd(
        [
            "ocamlfind",
            "ocamlopt",
            "-package",
            "frama-c.kernel,frama-c-eva.core,frama-c-callgraph.core,frama-c-security_slicing.core",
            "-w",
            "+a-4-9-26-27-32..42-44-45-69-70",
            "-shared",
            str(probe_copy),
            "-o",
            str(cmxs),
        ],
        build_dir,
        timeout=60,
    )
    if to or rc != 0 or not cmxs.is_file():
        raise RuntimeError(f"Failed to compile partb_probe.ml (rc={rc}, to={to}):\n{out}\n{err}")
    return cmxs


def _section(text: str, start: str, ends: list[str]) -> str:
    idx = text.find(start)
    if idx < 0:
        return ""
    sub = text[idx:]
    end = len(sub)
    for em in ends:
        pos = sub.find(em, len(start))
        if pos != -1 and pos < end:
            end = pos
    return sub[:end]


def _copy(live: Path, work: Path, names: list[str]) -> None:
    for n in names:
        shutil.copy2(live / n, work / n)


def _is_crash(rc: int | None, out: str, err: str) -> bool:
    comb = out + err
    return rc == 125 or "Unexpected error" in comb or "Assert_failure" in comb or "Stack overflow" in comb


def _case(
    cid: str,
    issue: int,
    role: str,
    sound: bool,
    crash: bool,
    timeout: bool,
    detail: str,
) -> dict[str, Any]:
    return {
        "id": cid,
        "subsystem": "specialized_analysis",
        "issue": issue,
        "role": role,
        "sound": sound,
        "crash": crash,
        "timeout": timeout,
        "detail": detail,
    }


def _sp18(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp18.c", "ctl_sp18.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-inout", "bug_sp18.c"], work)
    sec_b = _section(out_b, "InOut (internal) for function main:", ["[inout]"])
    op_b = _section(sec_b, "Operational inputs:", ["Operational inputs on termination:", "Sure outputs:"])
    sound_b = (
        (not to_b) and rc_b == 0 and re.search(r"\bg\b", op_b) is not None and re.search(r"\bc\b", op_b) is not None
    )
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-inout", "ctl_sp18.c"], work)
    sec_c = _section(out_c, "InOut (internal) for function main:", ["[inout]"])
    op_c = _section(sec_c, "Operational inputs:", ["Operational inputs on termination:", "Sure outputs:"])
    sound_c = (
        (not to_c) and rc_c == 0 and re.search(r"\bg\b", op_c) is not None and re.search(r"\bc\b", op_c) is not None
    )
    return [
        _case(
            "sp18_inout_nonterm_subcall",
            359,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"op_in={op_b.strip()!r}",
        ),
        _case(
            "sp18_inout_nonterm_subcall_ctrl",
            359,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp19(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp19.c", "ctl_sp19.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-inout", "bug_sp19.c"], work)
    sec_b = _section(out_b, "InOut (internal) for function f:", ["InOut (internal)", "[inout]"])
    term_b = _section(sec_b, "Operational inputs on termination:", ["Sure outputs:"])
    sound_b = (not to_b) and rc_b == 0 and re.search(r"\bg\b", term_b) is not None
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-inout", "ctl_sp19.c"], work)
    sec_c = _section(out_c, "InOut (internal) for function f:", ["InOut (internal)", "[inout]"])
    term_c = _section(sec_c, "Operational inputs on termination:", ["Sure outputs:"])
    sound_c = (not to_c) and rc_c == 0 and re.search(r"\bg\b", term_c) is not None
    return [
        _case(
            "sp19_inout_compound_init",
            360,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"term={term_b.strip()!r}",
        ),
        _case(
            "sp19_inout_compound_init_ctrl", 360, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"
        ),
    ]


def _sp20(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp20.c", "ctl_sp20.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-inout", "-input", "bug_sp20.c"], work)
    sec_b = _section(out_b, "InOut (internal) for function main:", ["[inout]"])
    op_b = _section(sec_b, "Operational inputs:", ["Operational inputs on termination:"])
    sure_b = _section(sec_b, "Sure outputs:", ["[inout]"])
    sound_b = (not to_b) and rc_b == 0 and re.search(r"\bv\b", op_b) is not None and re.search(r"\bv\b", sure_b) is None
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-inout", "-input", "ctl_sp20.c"], work)
    sec_c = _section(out_c, "InOut (internal) for function main:", ["[inout]"])
    op_c = _section(sec_c, "Operational inputs:", ["Operational inputs on termination:"])
    sound_c = (not to_c) and rc_c == 0 and re.search(r"\bv\b", op_c) is not None
    return [
        _case(
            "sp20_inout_volatile_sure_out",
            361,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"op_in={op_b.strip()!r}",
        ),
        _case(
            "sp20_inout_volatile_sure_out_ctrl",
            361,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp21(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp21.c", "ctl_sp21.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-deref", "bug_sp21.c"], work)
    sec_b = _section(out_b, "Derefs for function main:", ["[inout]"])
    sound_b = (not to_b) and rc_b == 0 and "s.b" in sec_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-deref", "ctl_sp21.c"], work)
    sec_c = _section(out_c, "Derefs for function main:", ["[inout]"])
    sound_c = (not to_c) and rc_c == 0 and "s.b" in sec_c
    return [
        _case(
            "sp21_inout_derefs_and_asm",
            362,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"deref={sec_b.strip()!r}",
        ),
        _case(
            "sp21_inout_derefs_and_asm_ctrl", 362, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"
        ),
    ]


def _sp22(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp22.c", "ctl_sp22.c"])
    dot_b = work / "bug_sp22.dot"
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-cg-no-services", "-cg-roots", "leaf", "-cg", str(dot_b), "bug_sp22.c"], work
    )
    txt_b = dot_b.read_text(encoding="utf-8", errors="replace") if dot_b.is_file() else ""
    sound_b = (not to_b) and rc_b == 0 and dot_b.is_file() and "leaf" in txt_b
    dot_c = work / "ctl_sp22.dot"
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-cg-no-services", "-cg-roots", "main", "-cg", str(dot_c), "ctl_sp22.c"], work
    )
    txt_c = dot_c.read_text(encoding="utf-8", errors="replace") if dot_c.is_file() else ""
    sound_c = (not to_c) and rc_c == 0 and dot_c.is_file() and "main" in txt_c and "leaf" in txt_c
    return [
        _case(
            "sp22_cg_subgraph_and_roots",
            363,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"leaf_in_dot={'leaf' in txt_b}",
        ),
        _case(
            "sp22_cg_subgraph_and_roots_ctrl",
            363,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp23(live: Path, work: Path, probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp23.c", "ctl_sp23.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "bug_sp23.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP23_nb_calls"},
    )
    sound_b = (not to_b) and rc_b == 0 and "SP23_NB_EDGES=1" in out_b and "SP23_NB_CALLS=1" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "ctl_sp23.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP23_nb_calls"},
    )
    sound_c = (not to_c) and rc_c == 0 and "SP23_NB_EDGES=0" in out_c and "SP23_NB_CALLS=0" in out_c
    return [
        _case(
            "sp23_cg_pruning_and_nb_calls",
            364,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} nb_calls_1={'SP23_NB_CALLS=1' in out_b}",
        ),
        _case(
            "sp23_cg_pruning_and_nb_calls_ctrl",
            364,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp24(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp24.c", "ctl_sp24.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-loop", "bug_sp24.c"], work)
    sound_b = (not to_b) and rc_b == 0 and re.search(r":\s*11\b", out_b) is not None
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-loop", "ctl_sp24.c"], work)
    sound_c = (not to_c) and rc_c == 0 and re.search(r":\s*11\b", out_c) is not None
    return [
        _case(
            "sp24_loop_not_cond",
            365,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} bound_11={re.search(r':\s*11\b', out_b) is not None}",
        ),
        _case("sp24_loop_not_cond_ctrl", 365, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"),
    ]


def _sp25(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp25.c", "ctl_sp25.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-loop", "bug_sp25.c"], work)
    sound_b = (not to_b) and rc_b == 0 and re.search(r":\s*10\b", out_b) is None
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-loop", "ctl_sp25.c"], work)
    sound_c = (not to_c) and rc_c == 0 and re.search(r":\s*10\b", out_c) is None
    return [
        _case(
            "sp25_loop_store_and_wraparound",
            366,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} no_false_10={re.search(r':\s*10\b', out_b) is None}",
        ),
        _case(
            "sp25_loop_store_and_wraparound_ctrl",
            366,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp26(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp26.c", "ctl_sp26.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-loop", "bug_sp26.c"], work)
    sound_b = (not to_b) and rc_b == 0 and re.search(r":\s*15\b", out_b) is not None
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-loop", "ctl_sp26.c"], work)
    sound_c = (not to_c) and rc_c == 0 and re.search(r":\s*15\b", out_c) is not None
    return [
        _case(
            "sp26_loop_bound_offset_and_dowhile",
            367,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} bound_15={re.search(r':\s*15\b', out_b) is not None}",
        ),
        _case(
            "sp26_loop_bound_offset_and_dowhile_ctrl",
            367,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp27(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp27.c", "ctl_sp27.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-loop", "bug_sp27.c"], work, timeout=HANG_TIMEOUT)
    sound_b = (not to_b) and rc_b == 0 and "[loop] Maximum number of iterations by loop:" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-loop", "ctl_sp27.c"], work)
    sound_c = (not to_c) and rc_c == 0 and re.search(r":\s*10\b", out_c) is not None
    return [
        _case(
            "sp27_loop_region_unreach_hang",
            368,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} to={to_b}",
        ),
        _case(
            "sp27_loop_region_unreach_hang_ctrl",
            368,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp28(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp28.c", "ctl_sp28.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-eva", "-nonterm", "bug_sp28.c"], work)
    sound_b = (not to_b) and rc_b == 0 and "non-terminating" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-eva", "-nonterm", "ctl_sp28.c"], work)
    sound_c = (not to_c) and rc_c == 0 and "non-terminating loop" in out_c
    return [
        _case(
            "sp28_nonterm_goto_and_dead_code",
            369,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} warned={'non-terminating' in out_b}",
        ),
        _case(
            "sp28_nonterm_goto_and_dead_code_ctrl",
            369,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp29(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp29.c", "ctl_sp29.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-eva", "-nonterm", "bug_sp29.c"], work)
    sound_b = (not to_b) and rc_b == 0 and "non-terminating function call" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-eva", "-nonterm", "ctl_sp29.c"], work)
    sound_c = (not to_c) and rc_c == 0 and "non-terminating function call" in out_c
    return [
        _case(
            "sp29_nonterm_spec_rec_and_ub",
            370,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} warned={'non-terminating function call' in out_b}",
        ),
        _case(
            "sp29_nonterm_spec_rec_and_ub_ctrl",
            370,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp30(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp30.c", "ctl_sp30.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "bug_sp30.c", "-volatile", "-then-on", "Volatile", "-print"], work
    )
    sound_b = (
        (not to_b) and rc_b == 0 and "rd_int((int volatile *)(& p))" not in out_b and "int volatile *q = p;" in out_b
    )
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "ctl_sp30.c", "-volatile", "-then-on", "Volatile", "-print"], work
    )
    sound_c = (
        (not to_c) and rc_c == 0 and "rd_int((int volatile *)(& p))" not in out_c and "int volatile *q = p;" in out_c
    )
    return [
        _case(
            "sp30_volatile_lpath_conflation",
            371,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} no_bad_hook={'rd_int((int volatile *)(& p))' not in out_b}",
        ),
        _case(
            "sp30_volatile_lpath_conflation_ctrl",
            371,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp31(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp31.c", "ctl_sp31.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "bug_sp31.c",
            "-volatile",
            "-volatile-binding",
            "wr_int",
            "-then-on",
            "Volatile",
            "-print",
        ],
        work,
    )
    sound_b = (not to_b) and rc_b == 0 and "wr_int(& x,42);" in out_b and "wr_int(& x,99);" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "ctl_sp31.c",
            "-volatile",
            "-volatile-binding",
            "wr_int",
            "-then-on",
            "Volatile",
            "-print",
        ],
        work,
    )
    sound_c = (not to_c) and rc_c == 0 and "wr_int(& x,42);" in out_c and "wr_int(& x,99);" in out_c
    return [
        _case(
            "sp31_volatile_init_const_and_stubs",
            372,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} hooked_42={'wr_int(& x,42);' in out_b}",
        ),
        _case(
            "sp31_volatile_init_const_and_stubs_ctrl",
            372,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp32(live: Path, work: Path, probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp32.c", "ctl_sp32.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "bug_sp32.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP32_sec_addr"},
    )
    m_fwd = re.search(r"SP32_FORWARD_COUNT=(\d+)", out_b)
    fwd_n = int(m_fwd.group(1)) if m_fwd else -1
    sound_b = (not to_b) and rc_b == 0 and fwd_n >= 3
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "ctl_sp32.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP32_sec_addr"},
    )
    m_fwd_c = re.search(r"SP32_FORWARD_COUNT=(\d+)", out_c)
    fwd_c = int(m_fwd_c.group(1)) if m_fwd_c else -1
    sound_c = (not to_c) and rc_c == 0 and fwd_c >= 2
    return [
        _case("sp32_sec_addr_and_inctrl", 373, "defect", sound_b, _is_crash(rc_b, out_b, err_b), to_b, f"fwd={fwd_n}"),
        _case(
            "sp32_sec_addr_and_inctrl_ctrl",
            373,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"fwd={fwd_c}",
        ),
    ]


def _sp33(live: Path, work: Path, probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp33.c", "ctl_sp33.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-no-variadic-translation", "bug_sp33.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP33_sec_top_crash"},
    )
    sound_b = (not to_b) and rc_b == 0 and "SP33_IMPACT_OK=true" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-no-variadic-translation", "ctl_sp33.c", "-load-module", str(probe)],
        work,
        env_extra={"SP_PROBE_MODE": "SP33_sec_top_crash"},
    )
    sound_c = (not to_c) and rc_c == 0 and "SP33_IMPACT_OK=true" in out_c
    return [
        _case(
            "sp33_sec_pdg_top_and_cli",
            374,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} ok={'SP33_IMPACT_OK=true' in out_b}",
        ),
        _case(
            "sp33_sec_pdg_top_and_cli_ctrl", 374, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"
        ),
    ]


def _sp34(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp34.c", "ctl_sp34.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-scf", "bug_sp34.c"], work)
    sound_b = (not to_b) and rc_b == 0 and "v * 0" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-scf", "ctl_sp34.c"], work)
    sound_c = (not to_c) and rc_c == 0 and "int x = v;" in out_c
    return [
        _case(
            "sp34_cp_volatile_fold",
            375,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} kept_v_mul_0={'v * 0' in out_b}",
        ),
        _case("sp34_cp_volatile_fold_ctrl", 375, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"),
    ]


def _sp35(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp35.c", "ctl_sp35.c"])
    out_b_c = work / "bug_sp35_folded.c"
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "bug_sp35.c", "-scf", "-then-on", "propagated", "-ocode", str(out_b_c), "-print"],
        work,
    )
    orig_b = _compile_and_run(work / "bug_sp35.c", work, "sp35_orig")
    fold_b = _compile_and_run(out_b_c, work, "sp35_fold") if out_b_c.is_file() else -1
    sound_b = (not to_b) and rc_b == 0 and orig_b == 1 and fold_b == 1
    out_c_c = work / "ctl_sp35_folded.c"
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "ctl_sp35.c", "-scf", "-then-on", "propagated", "-ocode", str(out_c_c), "-print"],
        work,
    )
    orig_c = _compile_and_run(work / "ctl_sp35.c", work, "sp35_ctl_orig")
    fold_c = _compile_and_run(out_c_c, work, "sp35_ctl_fold") if out_c_c.is_file() else -1
    sound_c = (not to_c) and rc_c == 0 and orig_c == 1 and fold_c == 1
    return [
        _case(
            "sp35_cp_float_prec_and_inf",
            376,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"orig={orig_b} fold={fold_b}",
        ),
        _case(
            "sp35_cp_float_prec_and_inf_ctrl",
            376,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"orig={orig_c} fold={fold_c}",
        ),
    ]


def _sp36(live: Path, work: Path, _probe: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp36.c", "ctl_sp36.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-scf", "bug_sp36.c"], work)
    sound_b = (not to_b) and rc_b == 0 and "10 / x" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-scf", "ctl_sp36.c"], work)
    sound_c = (not to_c) and rc_c == 0 and "10 / x" in out_c
    return [
        _case(
            "sp36_cp_ub_heap_and_zst",
            377,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} kept_div={'10 / x' in out_b}",
        ),
        _case(
            "sp36_cp_ub_heap_and_zst_ctrl", 377, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"
        ),
    ]


RUNNERS: tuple[tuple[str, Callable[[Path, Path, Path], list[dict[str, Any]]]], ...] = (
    ("sp18", _sp18),
    ("sp19", _sp19),
    ("sp20", _sp20),
    ("sp21", _sp21),
    ("sp22", _sp22),
    ("sp23", _sp23),
    ("sp24", _sp24),
    ("sp25", _sp25),
    ("sp26", _sp26),
    ("sp27", _sp27),
    ("sp28", _sp28),
    ("sp29", _sp29),
    ("sp30", _sp30),
    ("sp31", _sp31),
    ("sp32", _sp32),
    ("sp33", _sp33),
    ("sp34", _sp34),
    ("sp35", _sp35),
    ("sp36", _sp36),
)


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        sys.stderr.write("Usage: check_specialized_analysis.py <reproducers_dir> <out.json>\n")
        return 2
    live_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()

    workers = max(1, min(6, int(os.environ.get("V5_JOBS", "4"))))
    results: dict[str, list[dict[str, Any]]] = {}
    with tempfile.TemporaryDirectory(prefix="v5_sp2_") as tmp_s:
        tmp = Path(tmp_s)
        probe_dir = tmp / "probe_build"
        probe_dir.mkdir(parents=True, exist_ok=True)
        probe = _compile_probe(live_dir, probe_dir)

        def _exec(
            name: str, fn: Callable[[Path, Path, Path], list[dict[str, Any]]]
        ) -> tuple[str, list[dict[str, Any]]]:
            w = tmp / name
            w.mkdir(parents=True, exist_ok=True)
            return name, fn(live_dir, w, probe)

        with concurrent.futures.ThreadPoolExecutor(max_workers=workers) as pool:
            futs = [pool.submit(_exec, name, fn) for name, fn in RUNNERS]
            for fut in concurrent.futures.as_completed(futs):
                name, rows = fut.result()
                results[name] = rows

    ordered: list[dict[str, Any]] = []
    for name, _ in RUNNERS:
        ordered.extend(results[name])
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps({"cases": ordered}, indent=2) + "\n", encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
