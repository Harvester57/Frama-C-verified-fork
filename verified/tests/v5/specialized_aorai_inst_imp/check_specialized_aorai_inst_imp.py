#!/usr/bin/env python3
"""Live reproducer and control checker for SpecializedPlugins_core Part 1:
Aorai (#342-#350), Instantiate (#351-#355), and ACSL-Importer (#356-#358).

Usage:
    check_specialized_aorai_inst_imp.py <reproducers_dir> <out.json>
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
WP_TIMEOUT = 30


def _run_cmd(cmd: list[str], cwd: Path, timeout: int = DEFAULT_TIMEOUT) -> tuple[int | None, str, str, bool]:
    try:
        proc = subprocess.run(
            cmd,
            cwd=str(cwd),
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


def _compile_and_run(c_file: Path, work: Path, exe_name: str, extra: list[str] | None = None) -> int:
    exe = work / exe_name
    rc, out, err, to = _run_cmd(["gcc", "-O0", *(extra or []), str(c_file), "-o", str(exe)], work)
    if to or rc != 0:
        raise RuntimeError(f"gcc failed on {c_file.name}: {err or out}")
    rc2, _, _, to2 = _run_cmd([str(exe)], work)
    if to2 or rc2 is None:
        raise RuntimeError(f"exe {exe_name} timed out")
    return rc2


def _wp_proved(out: str) -> tuple[bool, int, int]:
    m = re.search(r"Proved goals:\s*(\d+)\s*/\s*(\d+)", out)
    if not m:
        return False, 0, 0
    p, t = int(m.group(1)), int(m.group(2))
    return (t > 0 and p == t), p, t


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
        "subsystem": "specialized_aorai_inst_imp",
        "issue": issue,
        "role": role,
        "sound": sound,
        "crash": crash,
        "timeout": timeout,
        "detail": detail,
    }


def _sp01(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp01.c", "bug_sp01.ya", "ctl_sp01.c", "ctl_sp01.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "bug_sp01.ya",
            "bug_sp01.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    enum_b = _section(out_b, "enum aorai_States", ["};"])
    sound_b = (not to_b) and rc_b == 0 and "S1" in enum_b and "S2" in enum_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "ctl_sp01.ya",
            "ctl_sp01.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    enum_c = _section(out_c, "enum aorai_States", ["};"])
    sound_c = (not to_c) and rc_c == 0 and "S2" in enum_c
    return [
        _case(
            "sp01_aorai_swap_rel",
            342,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} S2_present={'S2' in enum_b}",
        ),
        _case("sp01_aorai_swap_rel_ctrl", 342, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"),
    ]


def _sp02(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp02.c", "bug_sp02.ya", "ctl_sp02.c", "ctl_sp02.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "bug_sp02.ya", "bug_sp02.c", "-then-on", "aorai", "-print"], work
    )
    sound_b = (not to_b) and rc_b == 0 and "x == 0 && y == 0" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "ctl_sp02.ya", "ctl_sp02.c", "-then-on", "aorai", "-print"], work
    )
    sound_c = (not to_c) and rc_c == 0 and "x == 0 && y == 0" in out_c and "x != 0 && y == 1" in out_c
    return [
        _case(
            "sp02_aorai_simplify_clauses",
            343,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} xnor_preserved={'x == 0 && y == 0' in out_b}",
        ),
        _case(
            "sp02_aorai_simplify_clauses_ctrl",
            343,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp03(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp03.c", "bug_sp03.ya", "ctl_sp03.c", "ctl_sp03.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "bug_sp03.ya",
            "bug_sp03.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_b = (not to_b) and rc_b == 0 and "S3" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "ctl_sp03.ya",
            "ctl_sp03.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_c = (not to_c) and rc_c == 0 and "S3" in out_c and "1 == S3" in out_c
    return [
        _case(
            "sp03_aorai_positive_call_ret",
            344,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} S3_in_ast={'S3' in out_b}",
        ),
        _case(
            "sp03_aorai_positive_call_ret_ctrl",
            344,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp04(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp04.c", "bug_sp04.ya", "ctl_sp04.c", "ctl_sp04.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "bug_sp04.ya",
            "bug_sp04.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_b = (not to_b) and rc_b == 0 and "ensures \\false;" not in out_b and "S1" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "ctl_sp04.ya",
            "ctl_sp04.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_c = (not to_c) and rc_c == 0 and "ensures aorai_CurStates == S1;" in out_c and "ensures \\false;" not in out_c
    return [
        _case(
            "sp04_aorai_init_eval",
            345,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} no_ensures_false={'ensures \\false;' not in out_b}",
        ),
        _case("sp04_aorai_init_eval_ctrl", 345, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"),
    ]


def _sp05(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp05.c", "bug_sp05.ya", "ctl_sp05.c", "ctl_sp05.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "bug_sp05.ya", "bug_sp05.c", "-then-on", "aorai", "-print"], work
    )
    sound_b = (not to_b) and rc_b == 0 and "1 <= aorai_counter" in out_b and "3 <= aorai_counter" not in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "ctl_sp05.ya", "ctl_sp05.c", "-then-on", "aorai", "-print"], work
    )
    sound_c = (not to_c) and rc_c == 0 and "1 <= aorai_counter" in out_c and "3 <= aorai_counter" not in out_c
    return [
        _case(
            "sp05_aorai_included_range",
            346,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} sound_lb={'1 <= aorai_counter' in out_b}",
        ),
        _case(
            "sp05_aorai_included_range_ctrl", 346, "control", sound_c, _is_crash(rc_c, out_c, err_c), to_c, f"rc={rc_c}"
        ),
    ]


def _sp06(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp06.c", "bug_sp06.ya", "ctl_sp06.c", "ctl_sp06.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "bug_sp06.ya",
            "bug_sp06.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_b = (
        (not to_b) and rc_b == 0 and "requires aorai_CurStates == S0;" in out_b and "requires \\false;" not in out_b
    )
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "ctl_sp06.ya",
            "ctl_sp06.c",
            "-aorai-acceptance",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    sound_c = (
        (not to_c) and rc_c == 0 and "requires aorai_CurStates == S0;" in out_c and "requires \\false;" not in out_c
    )
    return [
        _case(
            "sp06_aorai_nested_loop_exit",
            347,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} req_s0={'requires aorai_CurStates == S0;' in out_b}",
        ),
        _case(
            "sp06_aorai_nested_loop_exit_ctrl",
            347,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp07(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp07.c", "bug_sp07.ya", "ctl_sp07.c", "ctl_sp07.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "bug_sp07.ya", "bug_sp07.c", "-then-on", "aorai", "-print"], work
    )
    sound_b = (not to_b) and rc_b == 0 and "\\old(aorai_m) == 0" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "ctl_sp07.ya", "ctl_sp07.c", "-then-on", "aorai", "-print"], work
    )
    sound_c = (
        (not to_c)
        and rc_c == 0
        and "ensures aorai_CurStates == S3 ==> aorai_m == 0;" in out_c
        and "aorai_m == \\at(1,Pre)" not in out_c
    )
    return [
        _case(
            "sp07_aorai_post_and_loop_label",
            348,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} old_wrapped={'\\old(aorai_m) == 0' in out_b}",
        ),
        _case(
            "sp07_aorai_post_and_loop_label_ctrl",
            348,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp08(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp08.c", "bug_sp08.ya", "ctl_sp08.c", "ctl_sp08.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "bug_sp08.ya", "bug_sp08.c", "-then-on", "aorai", "-print"], work
    )
    sound_b = (not to_b) and rc_b == 0 and "aorai_m = 42;" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "ctl_sp08.ya", "ctl_sp08.c", "-then-on", "aorai", "-print"], work
    )
    sound_c = (not to_c) and rc_c == 0 and "aorai_m = 42;" in out_c
    return [
        _case(
            "sp08_aorai_other_and_sub_assoc",
            349,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} action_preserved={'aorai_m = 42;' in out_b}",
        ),
        _case(
            "sp08_aorai_other_and_sub_assoc_ctrl",
            349,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp09(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp09.c", "bug_sp09.ya", "ctl_sp09.c", "ctl_sp09.ya"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-aorai-automata",
            "bug_sp09.ya",
            "bug_sp09.c",
            "-aorai-spec-off",
            "-then-on",
            "aorai",
            "-print",
        ],
        work,
    )
    main_pre_b = _section(out_b, "void main_pre_func", ["return;"])
    sound_b = (not to_b) and rc_b == 0 and "aorai_CurStates = S1;" in main_pre_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-aorai-automata", "ctl_sp09.ya", "ctl_sp09.c", "-then-on", "aorai", "-print"], work
    )
    main_pre_c = _section(out_c, "void main_pre_func", ["return;"])
    sound_c = (not to_c) and rc_c == 0 and "aorai_CurStates = S1;" in main_pre_c
    return [
        _case(
            "sp09_aorai_spec_off_and_assigns",
            350,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} s1_trans={'aorai_CurStates = S1;' in main_pre_b}",
        ),
        _case(
            "sp09_aorai_spec_off_and_assigns_ctrl",
            350,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp10(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp10.c", "ctl_sp10.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_memmove",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "5",
            "bug_sp10.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_b, p_b, t_b = _wp_proved(out_b)
    gcc_b = _compile_and_run(work / "bug_sp10.c", work, "sp10_bug")
    sound_b = (not to_b) and rc_b == 0 and (not proved_b) and t_b > 0 and gcc_b == 2
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_memmove",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "5",
            "ctl_sp10.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_c, p_c, t_c = _wp_proved(out_c)
    gcc_c = _compile_and_run(work / "ctl_sp10.c", work, "sp10_ctl")
    sound_c = (not to_c) and rc_c == 0 and proved_c and gcc_c == 2
    return [
        _case(
            "sp10_inst_memmove_old",
            351,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"wp={p_b}/{t_b} gcc={gcc_b}",
        ),
        _case(
            "sp10_inst_memmove_old_ctrl",
            351,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"wp={p_c}/{t_c} gcc={gcc_c}",
        ),
    ]


def _sp11(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp11.c", "ctl_sp11.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_memset_arr",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "5",
            "bug_sp11.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_b, p_b, t_b = _wp_proved(out_b)
    gcc_b = _compile_and_run(work / "bug_sp11.c", work, "sp11_bug")
    sound_b = (not to_b) and rc_b == 0 and (not proved_b) and t_b > 0 and gcc_b == 1
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_memset_int",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "3",
            "ctl_sp11.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_c, p_c, t_c = _wp_proved(out_c)
    sound_c = (not to_c) and rc_c == 0 and (not proved_c) and "aligned_end" in out_c
    return [
        _case(
            "sp11_inst_memset_align_and_bits",
            352,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"wp={p_b}/{t_b} gcc={gcc_b}",
        ),
        _case(
            "sp11_inst_memset_align_and_bits_ctrl",
            352,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"wp={p_c}/{t_c}",
        ),
    ]


def _sp12(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp12.c", "ctl_sp12.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_float",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "5",
            "bug_sp12.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_b, p_b, t_b = _wp_proved(out_b)
    gcc_b = _compile_and_run(work / "bug_sp12.c", work, "sp12_bug")
    sound_b = (not to_b) and rc_b == 0 and (not proved_b) and t_b > 0 and gcc_b == 1
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-wp",
            "-wp-fct",
            "test_float",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "2",
            "ctl_sp12.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_c, p_c, t_c = _wp_proved(out_c)
    sound_c = (not to_c) and rc_c == 0 and (not proved_c) and p_c < t_c
    return [
        _case(
            "sp12_inst_memcmp_pad_float",
            353,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"wp={p_b}/{t_b} gcc={gcc_b}",
        ),
        _case(
            "sp12_inst_memcmp_pad_float_ctrl",
            353,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"wp={p_c}/{t_c}",
        ),
    ]


def _sp13(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp13.c", "ctl_sp13.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(["frama-c", "-no-unicode", "-instantiate", "-print", "bug_sp13.c"], work)
    sound_b = (not to_b) and rc_b == 0 and "i < 0 || i >" in out_b and "\\let __fc_len = (num * size)" in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-instantiate", "-print", "ctl_sp13.c"], work)
    sound_c = (
        (not to_c)
        and rc_c == 0
        and "\\let __fc_flexlen = (size - 4) / 4;" in out_c
        and "0 <= j1 < __fc_flexlen" in out_c
        and "i < 0 && i >" not in out_c
    )
    return [
        _case(
            "sp13_inst_calloc_and_allocable",
            354,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} or_axiom={'i < 0 || i >' in out_b}",
        ),
        _case(
            "sp13_inst_calloc_and_allocable_ctrl",
            354,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp14(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp14.c", "ctl_sp14.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-instantiate",
            "-wp",
            "-wp-fct",
            "test_memcpy",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "5",
            "bug_sp14.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_b, p_b, t_b = _wp_proved(out_b)
    gcc_b = _compile_and_run(work / "bug_sp14.c", work, "sp14_bug", extra=["-fno-builtin"])
    sound_b = (not to_b) and rc_b == 0 and (not proved_b) and t_b > 0 and gcc_b == 1
    rc_c, out_c, err_c, to_c = _run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-wp",
            "-wp-fct",
            "test_memcpy",
            "-wp-prover",
            "alt-ergo",
            "-wp-timeout",
            "2",
            "ctl_sp14.c",
        ],
        work,
        timeout=WP_TIMEOUT,
    )
    proved_c, p_c, t_c = _wp_proved(out_c)
    gcc_c = _compile_and_run(work / "ctl_sp14.c", work, "sp14_ctl", extra=["-fno-builtin"])
    sound_c = (not to_c) and rc_c == 0 and (not proved_c) and p_c < t_c and gcc_c == 1
    return [
        _case(
            "sp14_inst_user_hijack_and_types",
            355,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"wp={p_b}/{t_b} gcc={gcc_b}",
        ),
        _case(
            "sp14_inst_user_hijack_and_types_ctrl",
            355,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"wp={p_c}/{t_c} gcc={gcc_c}",
        ),
    ]


def _sp15(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp15.c", "ctl_sp15.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-acsl-import-unroll-loop-conditions", "-eva", "bug_sp15.c"], work
    )
    gcc_b = _compile_and_run(work / "bug_sp15.c", work, "sp15_bug")
    sound_b = (not to_b) and rc_b == 0 and "NON TERMINATING FUNCTION" not in out_b and "40" in out_b and gcc_b == 40
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "-eva", "ctl_sp15.c"], work)
    sound_c = (not to_c) and rc_c == 0 and "NON TERMINATING FUNCTION" not in out_c and "40" in out_c
    return [
        _case(
            "sp15_acsl_unroll_for_continue",
            356,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} gcc={gcc_b}",
        ),
        _case(
            "sp15_acsl_unroll_for_continue_ctrl",
            356,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp16(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp16.c", "bug_sp16.acsl", "ctl_sp16.c"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-acsl-import", "bug_sp16.acsl", "-check", "-print", "bug_sp16.c"], work
    )
    sound_b = (not to_b) and rc_b == 0 and "\\at(x,Pre) == 10" in out_b and "\\at(x_0,Pre)" not in out_b
    rc_c, out_c, err_c, to_c = _run_cmd(["frama-c", "-no-unicode", "ctl_sp16.c"], work)
    comb_c = out_c + err_c
    sound_c = (not to_c) and rc_c == 1 and ("unbound logic variable x" in comb_c or "annot-error" in comb_c)
    return [
        _case(
            "sp16_acsl_label_and_tu_scope",
            357,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} bound_formal={'\\at(x,Pre) == 10' in out_b}",
        ),
        _case(
            "sp16_acsl_label_and_tu_scope_ctrl",
            357,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


def _sp17(live: Path, work: Path) -> list[dict[str, Any]]:
    _copy(live, work, ["bug_sp17.c", "bug_sp17.acsl", "ctl_sp17.c", "ctl_sp17.acsl", "ctl_sp17_inc.acsl"])
    rc_b, out_b, err_b, to_b = _run_cmd(
        ["frama-c", "-no-unicode", "-acsl-import", "bug_sp17.acsl", "-print", "bug_sp17.c"], work, timeout=HANG_TIMEOUT
    )
    comb_b = out_b + err_b
    sound_b = (not to_b) and rc_b == 1 and "cyclic ACSL include" in comb_b and "Stack overflow" not in comb_b
    rc_c, out_c, err_c, to_c = _run_cmd(
        ["frama-c", "-no-unicode", "-acsl-import", "ctl_sp17.acsl", "-print", "ctl_sp17.c"], work
    )
    sound_c = (not to_c) and rc_c == 0 and "assigns \\nothing;" in out_c
    return [
        _case(
            "sp17_acsl_funspec_and_include",
            358,
            "defect",
            sound_b,
            _is_crash(rc_b, out_b, err_b),
            to_b,
            f"rc={rc_b} to={to_b}",
        ),
        _case(
            "sp17_acsl_funspec_and_include_ctrl",
            358,
            "control",
            sound_c,
            _is_crash(rc_c, out_c, err_c),
            to_c,
            f"rc={rc_c}",
        ),
    ]


RUNNERS: tuple[tuple[str, Callable[[Path, Path], list[dict[str, Any]]]], ...] = (
    ("sp01", _sp01),
    ("sp02", _sp02),
    ("sp03", _sp03),
    ("sp04", _sp04),
    ("sp05", _sp05),
    ("sp06", _sp06),
    ("sp07", _sp07),
    ("sp08", _sp08),
    ("sp09", _sp09),
    ("sp10", _sp10),
    ("sp11", _sp11),
    ("sp12", _sp12),
    ("sp13", _sp13),
    ("sp14", _sp14),
    ("sp15", _sp15),
    ("sp16", _sp16),
    ("sp17", _sp17),
)


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        sys.stderr.write("Usage: check_specialized_aorai_inst_imp.py <reproducers_dir> <out.json>\n")
        return 2
    live_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()

    workers = max(1, min(6, int(os.environ.get("V5_JOBS", "4"))))
    results: dict[str, list[dict[str, Any]]] = {}
    with tempfile.TemporaryDirectory(prefix="v5_sp1_") as tmp_s:
        tmp = Path(tmp_s)

        def _exec(name: str, fn: Callable[[Path, Path], list[dict[str, Any]]]) -> tuple[str, list[dict[str, Any]]]:
            w = tmp / name
            w.mkdir(parents=True, exist_ok=True)
            return name, fn(live_dir, w)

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
