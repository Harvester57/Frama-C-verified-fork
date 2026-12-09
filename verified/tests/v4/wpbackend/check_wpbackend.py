#!/usr/bin/env python3
"""Live reproducer and paired-control checker for Unified Drop-In v4 WpBackend_core
(issues #299-#310).

Usage:
    check_wpbackend.py <repro_dir> <out.json>

Emits JSON {"cases": [...]} where each case has:
    id, subsystem ("wpbackend"), issue (int), role ("defect" | "control"),
    exit, crash, timeout, observed, sound (bool).

Always passes -wp-cache none on WP invocations and executes on a scratch copy
of <repro_dir> so session directories and .sav files never pollute the tree.
"""

from __future__ import annotations

import json
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

PROVED_RE = re.compile(r"Proved goals:\s+(\d+)\s*/\s*(\d+)")
WP_COMMON = ["-wp-cache", "none", "-wp-timeout", "10"]


def _norm(text: str) -> str:
    return re.sub(r"\s+", " ", text)


def _proved(out: str) -> tuple[int, int] | None:
    m = PROVED_RE.findall(out)
    return (int(m[-1][0]), int(m[-1][1])) if m else None


def _all_proved(out: str) -> bool:
    p = _proved(out)
    return p is not None and p[1] > 0 and p[0] == p[1]


def _not_all_proved(out: str) -> bool:
    p = _proved(out)
    return p is not None and p[1] > 0 and p[0] < p[1]


def _has_crash(code: int, out: str) -> bool:
    low = out.lower()
    return (
        code == 125
        or "unexpected error" in low
        or "assertion failed" in low
        or "fatal error" in low
        or "z.overflow" in low
        or "uncaught exception" in low
    )


def _run(cmd: list[str], cwd: Path, timeout: int = 60) -> tuple[int, str, bool]:
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
            capture_output=True,
            text=True,
            timeout=timeout,
            errors="replace",
        )
        return proc.returncode, proc.stdout + proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        so = exc.stdout if isinstance(exc.stdout, str) else ""
        se = exc.stderr if isinstance(exc.stderr, str) else ""
        return 124, so + se, True


def _wp_cmd(args: list[str]) -> list[str]:
    return ["frama-c", "-no-unicode", "-wp", *WP_COMMON, *args]


def _proved_str(out: str) -> str:
    p = _proved(out)
    return f"{p[0]}/{p[1]}" if p is not None else "none"


def run_all(repro_dir: Path) -> list[dict[str, Any]]:
    cases: list[dict[str, Any]] = []

    with tempfile.TemporaryDirectory(prefix="wpbackend_check_") as tmp_s:
        work = Path(tmp_s) / "live"
        shutil.copytree(repro_dir, work)

        def add_case(
            cid: str,
            issue: int,
            role: str,
            code: int,
            out: str,
            timeout: bool,
            observed: str,
            sound: bool,
        ) -> None:
            cases.append(
                {
                    "id": cid,
                    "subsystem": "wpbackend",
                    "issue": issue,
                    "role": role,
                    "exit": code,
                    "crash": _has_crash(code, out),
                    "timeout": timeout,
                    "observed": observed,
                    "sound": bool(sound),
                }
            )

        # ------------------------------------------------------------------
        # #299: nested-sequent step selection (Wp.rewrite / absurd / contrapose)
        # ------------------------------------------------------------------
        for suffix, sess, cfile in [
            ("rewrite-right", "s_rewrite_right", "rw.c"),
            ("rewrite-left", "s_rewrite_left", "rw.c"),
            ("absurd", "s_absurd", "ab.c"),
            ("contrapose", "s_contrapose", "ab.c"),
        ]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "script,alt-ergo", "-wp-session", sess, cfile]),
                work / "tac_nested",
            )
            ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
            add_case(
                f"wpbackend-299-{suffix}",
                299,
                "defect",
                code,
                out,
                to,
                f"proved={_proved_str(out)}",
                ok,
            )

        for suffix, cfile in [("ctl-rw", "rw.c"), ("ctl-ab", "ab.c")]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", cfile]),
                work / "tac_nested",
            )
            ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
            add_case(
                f"wpbackend-299-{suffix}",
                299,
                "control",
                code,
                out,
                to,
                f"proved={_proved_str(out)}",
                ok,
            )

        # ------------------------------------------------------------------
        # #300: TacSplit forall/if preserves Forall quantifier
        # ------------------------------------------------------------------
        for suffix, sess, cfile in [("n", "s_n", "n.c"), ("n2", "s_n2", "n2.c")]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "script,alt-ergo,z3,cvc5", "-wp-session", sess, cfile]),
                work / "tac_split",
            )
            n = _norm(out)
            has_tac = "(Tactic)" in n
            no_err = "Script Error" not in n
            ok = (code == 0) and (not _has_crash(code, out)) and has_tac and no_err and _all_proved(out)
            add_case(
                f"wpbackend-300-{suffix}",
                300,
                "defect",
                code,
                out,
                to,
                f"proved={_proved_str(out)},tactic={has_tac},no_script_err={no_err}",
                ok,
            )

        for suffix, cfile in [("ctl-n", "n.c"), ("ctl-n2", "n2.c")]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", cfile]),
                work / "tac_split",
            )
            ok = (code == 0) and (not _has_crash(code, out)) and _all_proved(out)
            add_case(
                f"wpbackend-300-{suffix}",
                300,
                "control",
                code,
                out,
                to,
                f"proved={_proved_str(out)}",
                ok,
            )

        # ------------------------------------------------------------------
        # #301: overloaded logic symbol name collision
        # ------------------------------------------------------------------
        for suffix, cfile in [("ensures", "overload.c"), ("lemma", "overload_lemma.c")]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "alt-ergo,z3", cfile]),
                work / "why3",
            )
            ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
            add_case(
                f"wpbackend-301-{suffix}",
                301,
                "defect",
                code,
                out,
                to,
                f"proved={_proved_str(out)}",
                ok,
            )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "ctl_overload.c"]),
            work / "why3",
        )
        ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
        add_case(
            "wpbackend-301-ctl",
            301,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)}",
            ok,
        )

        # ------------------------------------------------------------------
        # #302: Qed.Symbol.use int.MinMax / real.MinMax scope clash
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "minmax.c"]),
            work / "why3",
        )
        clash = "already defined" in _norm(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not clash) and _all_proved(out)
        add_case(
            "wpbackend-302-minmax",
            302,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},clash={clash}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "ctl_minmax.c"]),
            work / "why3",
        )
        clash = "already defined" in _norm(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not clash) and _all_proved(out)
        add_case(
            "wpbackend-302-ctl",
            302,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)},clash={clash}",
            ok,
        )

        # ------------------------------------------------------------------
        # #303: ExportWhy3 trigger mapMap.set typo
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "trigger_set.c"]),
            work / "why3",
        )
        n = _norm(out)
        bad = ("mapMap" in n) or ("Library file not found" in n)
        p = _proved(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not bad) and (p == (1, 2))
        add_case(
            "wpbackend-303-trigger-set",
            303,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},mapMap_err={bad}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "ctl_trigger_set.c"]),
            work / "why3",
        )
        n = _norm(out)
        bad = "mapMap" in n
        p = _proved(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not bad) and (p == (1, 2))
        add_case(
            "wpbackend-303-ctl",
            303,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)}",
            ok,
        )

        # ------------------------------------------------------------------
        # #304: ExportWhy3 trigger unbound variable crash
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "trigger_unbound.c"]),
            work / "why3",
        )
        n = _norm(out)
        unbound = "Unbound variable" in n
        p = _proved(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not unbound) and (p == (1, 2))
        add_case(
            "wpbackend-304-trigger-unbound",
            304,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},unbound={unbound}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3", "ctl_trigger_unbound.c"]),
            work / "why3",
        )
        n = _norm(out)
        unbound = "Unbound variable" in n
        p = _proved(out)
        ok = (code == 0) and (not _has_crash(code, out)) and (not unbound) and (p == (1, 2))
        add_case(
            "wpbackend-304-ctl",
            304,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)}",
            ok,
        )

        # ------------------------------------------------------------------
        # #305: -wp-model real hex float literal 0x1.8p1f
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-model", "real", "-wp-rte", "-wp-prover", "alt-ergo,z3", "hexfloat.c"]),
            work / "why3",
        )
        ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
        add_case(
            "wpbackend-305-hexfloat",
            305,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-model", "real", "-wp-rte", "-wp-prover", "alt-ergo,z3", "ctl_hexfloat.c"]),
            work / "why3",
        )
        ok = (code == 0) and (not _has_crash(code, out)) and _not_all_proved(out)
        add_case(
            "wpbackend-305-ctl",
            305,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)}",
            ok,
        )

        # ------------------------------------------------------------------
        # #306: multi-behavior shared proof status
        # ------------------------------------------------------------------
        for suffix, cfile, bad_str, good_str in [
            (
                "assert",
                "bhv.c",
                "[ Valid ] Assertion for 'A,B' 'pos'",
                "[ - ] Assertion for 'A,B' 'pos'",
            ),
            (
                "loop",
                "bhv_loop.c",
                "[ Valid ] Invariant for 'A,B' 'inv'",
                "[ - ] Invariant for 'A,B' 'inv'",
            ),
        ]:
            code, out, to = _run(
                _wp_cmd(["-wp-prover", "alt-ergo", cfile, "-then", "-report"]),
                work / "pipeline",
            )
            n = _norm(out)
            is_valid = bad_str in n
            is_unknown = good_str in n
            ok = (
                (code == 0)
                and (not _has_crash(code, out))
                and _not_all_proved(out)
                and (not is_valid)
                and is_unknown
            )
            add_case(
                f"wpbackend-306-{suffix}",
                306,
                "defect",
                code,
                out,
                to,
                f"proved={_proved_str(out)},valid={is_valid},unknown={is_unknown}",
                ok,
            )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo", "ctl_bhv.c", "-then", "-report"]),
            work / "pipeline",
        )
        has_unknown_b = "[ - ] Assertion for 'B' 'posB'" in _norm(out)
        ok = (code == 0) and (not _has_crash(code, out)) and has_unknown_b
        add_case(
            "wpbackend-306-ctl",
            306,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)},unknown_B={has_unknown_b}",
            ok,
        )

        # ------------------------------------------------------------------
        # #307: malformed session script JSON crash
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "script,alt-ergo", "-wp-session", "S_bad", "s.c"]),
            work / "pipeline",
        )
        crashed = _has_crash(code, out) or ("Fclib.Json.Error" in out)
        ok = (code == 0) and (not crashed) and _not_all_proved(out)
        add_case(
            "wpbackend-307-json-crash",
            307,
            "defect",
            code,
            out,
            to,
            f"exit={code},crash={crashed},proved={_proved_str(out)}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "script,alt-ergo", "-wp-session", "S_ctl", "s.c"]),
            work / "pipeline",
        )
        n = _norm(out)
        has_se = "Script Error" in n
        ok = (code == 0) and (not _has_crash(code, out)) and has_se
        add_case(
            "wpbackend-307-ctl",
            307,
            "control",
            code,
            out,
            to,
            f"script_error={has_se}",
            ok,
        )

        # ------------------------------------------------------------------
        # #308: asm goto CFG edges & reachability
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", "asmgoto.c", "-then", "-report"]),
            work / "cfg",
        )
        n = _norm(out)
        is_valid = "[ Valid ] Assertion 'A'" in n
        is_unknown = "[ - ] Assertion 'A'" in n
        ok = (code == 0) and (not _has_crash(code, out)) and (not is_valid) and is_unknown
        add_case(
            "wpbackend-308-asmgoto",
            308,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},valid={is_valid},unknown={is_unknown}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", "asmgoto2.c", "-then", "-report"]),
            work / "cfg",
        )
        n = _norm(out)
        is_partial = "[ Partial ] Assertion 'A'" in n
        is_valid2 = "[ Valid ] Assertion 'A'" in n
        is_unknown2 = "[ - ] Assertion 'A'" in n
        ok = (
            (code == 0)
            and (not _has_crash(code, out))
            and (not is_partial)
            and (not is_valid2)
            and is_unknown2
            and _not_all_proved(out)
        )
        add_case(
            "wpbackend-308-asmgoto2",
            308,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},partial={is_partial},unknown={is_unknown2}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", "ctl_asmgoto.c", "-then", "-report"]),
            work / "cfg",
        )
        is_unknown_c = "[ - ] Assertion 'A'" in _norm(out)
        ok = (code == 0) and (not _has_crash(code, out)) and is_unknown_c
        add_case(
            "wpbackend-308-ctl",
            308,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)},unknown={is_unknown_c}",
            ok,
        )

        # ------------------------------------------------------------------
        # #309: backward goto cycle premature Termination-condition Valid
        # ------------------------------------------------------------------
        code, out, to = _run(
            [
                "bash",
                "-c",
                "frama-c -no-unicode -wp -wp-cache none -wp-timeout 10 "
                "-wp-prover alt-ergo,z3,cvc5 -wp-fct spin spin.c -save spin.sav; "
                "frama-c -no-unicode -load $(ls spin.sav.error 2>/dev/null || echo spin.sav) -report",
            ],
            work / "cfg",
        )
        n = _norm(out)
        is_valid = '[ Valid ] Termination-condition ("spin.c", line 1)' in n
        is_unknown = '[ - ] Termination-condition ("spin.c", line 1)' in n
        ok = (not _has_crash(code, out)) and (not is_valid) and is_unknown
        add_case(
            "wpbackend-309-spin",
            309,
            "defect",
            code,
            out,
            to,
            f"valid={is_valid},unknown={is_unknown}",
            ok,
        )

        code, out, to = _run(
            [
                "bash",
                "-c",
                "frama-c -no-unicode -wp -wp-cache none -wp-timeout 10 "
                "-wp-prover alt-ergo,z3,cvc5 -wp-fct spin ctl_spin.c -save c.sav; "
                "frama-c -no-unicode -load $(ls c.sav.error 2>/dev/null || echo c.sav) -report",
            ],
            work / "cfg",
        )
        n = _norm(out)
        is_unknown_c = '[ - ] Termination-condition ("ctl_spin.c", line 1)' in n
        ok = (not _has_crash(code, out)) and is_unknown_c
        add_case(
            "wpbackend-309-ctl",
            309,
            "control",
            code,
            out,
            to,
            f"unknown={is_unknown_c}",
            ok,
        )

        # ------------------------------------------------------------------
        # #310: constructor writes before main
        # ------------------------------------------------------------------
        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", "ctor.c", "-then", "-report"]),
            work / "cfg",
        )
        n = _norm(out)
        is_valid = "[ Valid ] Check 'M_ctor'" in n
        is_unknown = "[ - ] Check 'M_ctor'" in n
        ok = (code == 0) and (not _has_crash(code, out)) and (not is_valid) and is_unknown
        add_case(
            "wpbackend-310-ctor",
            310,
            "defect",
            code,
            out,
            to,
            f"proved={_proved_str(out)},valid={is_valid},unknown={is_unknown}",
            ok,
        )

        code, out, to = _run(
            _wp_cmd(["-wp-prover", "alt-ergo,z3,cvc5", "ctl_ctor.c", "-then", "-report"]),
            work / "cfg",
        )
        is_unknown_c = "[ - ] Check 'M_ctor'" in _norm(out)
        ok = (code == 0) and (not _has_crash(code, out)) and is_unknown_c
        add_case(
            "wpbackend-310-ctl",
            310,
            "control",
            code,
            out,
            to,
            f"proved={_proved_str(out)},unknown={is_unknown_c}",
            ok,
        )

    return cases


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        print(f"Usage: {argv[0]} <repro_dir> <out.json>", file=sys.stderr)
        return 2
    repro_dir = Path(argv[1]).resolve()
    out_path = Path(argv[2]).resolve()
    cases = run_all(repro_dir)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps({"cases": cases}, indent=2) + "\n", encoding="utf-8")
    defects = [c for c in cases if c["role"] == "defect"]
    controls = [c for c in cases if c["role"] == "control"]
    d_ok = sum(1 for c in defects if c["sound"])
    c_ok = sum(1 for c in controls if c["sound"])
    crashes = sum(1 for c in cases if c["crash"])
    print(
        f"[check_wpbackend] defects_sound={d_ok}/{len(defects)} "
        f"controls_sound={c_ok}/{len(controls)} crashes={crashes}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
