#!/usr/bin/env python3
"""Drop-in v4 verification harness for KernelSpec_core (#212-#215, #222-#226).

Usage:
    python3 check_kernelspec.py <repro_dir> <out.json>

Runs all 11 live defect reproducers (9 issues, including both #222 variants and
the #225 RTE variant) and all 9 paired controls against the `frama-c` binary in
PATH, emitting JSON {"cases": [...]} where each case contains:
  id, subsystem, issue, role, exit, crash, timeout, observed, sound.
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any


CRASH_MARKERS = (
    "Fatal error",
    "Unexpected error",
    "Current source was:",
    "Plug-in",
    "Assert_failure",
    "Stack_overflow",
    "Out_of_memory",
)


def flat(text: str) -> str:
    return re.sub(r"\s+", " ", text)


def is_crash(rc: int, out: str) -> bool:
    if rc < 0:
        return True
    if "Unexpected error" in out or "Assert_failure" in out or "Fatal error: exception" in out:
        return True
    if "kernel invariant broken" in out or "invariant of consolidation broken" in out:
        return True
    return False


def run_cmd(
    cmd: list[str],
    cwd: Path,
    env: dict[str, str] | None = None,
    timeout: int = 180,
) -> tuple[int, str, bool]:
    full_env = dict(os.environ)
    if env:
        full_env.update(env)
    try:
        proc = subprocess.run(
            cmd,
            cwd=str(cwd),
            env=full_env,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=timeout,
            errors="replace",
        )
        return proc.returncode, proc.stdout, False
    except subprocess.TimeoutExpired as exc:
        partial = exc.stdout if isinstance(exc.stdout, str) else ""
        return 124, partial + "\nTIMEOUT", True


def build_probe(repro_dir: Path, work_dir: Path) -> Path:
    probe_src = repro_dir / "kernelspec_probe.ml"
    dst_src = work_dir / "kernelspec_probe.ml"
    dst_cmxs = work_dir / "kernelspec_probe.cmxs"
    shutil.copy(probe_src, dst_src)
    rc, out, timed_out = run_cmd(
        [
            "ocamlfind",
            "ocamlopt",
            "-shared",
            "-package",
            "frama-c.kernel",
            "-open",
            "Frama_c_kernel",
            "-w",
            "-4-9-26-27-32..42-44-45-69-70",
            str(dst_src),
            "-o",
            str(dst_cmxs),
        ],
        cwd=work_dir,
        timeout=120,
    )
    if rc != 0 or timed_out or not dst_cmxs.exists():
        raise RuntimeError(f"Failed to compile kernelspec_probe.cmxs (rc={rc}): {out[-600:]}")
    return dst_cmxs


def make_case(
    cid: str,
    issue: int,
    role: str,
    rc: int,
    crash: bool,
    timeout: bool,
    observed: str,
    sound: bool,
) -> dict[str, Any]:
    return {
        "id": cid,
        "subsystem": "kernelspec",
        "issue": issue,
        "role": role,
        "exit": rc,
        "crash": crash,
        "timeout": timeout,
        "observed": observed,
        "sound": bool(sound and not crash and not timeout),
    }


def extract_probe_status(out: str, order: int, name: str) -> str | None:
    m = re.search(rf"\[ks-probe\] order {order} consolidated {re.escape(name)}: (\S+)", out)
    return m.group(1) if m else None


def run_all(repro_dir: Path) -> list[dict[str, Any]]:
    cases: list[dict[str, Any]] = []
    with tempfile.TemporaryDirectory(prefix="ks_v4_check_") as td:
        root_work = Path(td)
        probe = build_probe(repro_dir, root_work)

        # ------------------------------------------------------------------ #
        # #212: cycle_memo_order (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid in (
            ("defect", "bug_cycle_memo_order.c", "212_cycle_memo_order"),
            ("control", "ctrl_cycle_memo_order.c", "212_cycle_memo_order_ctrl"),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc1, out1, to1 = run_cmd(
                [
                    "frama-c", str(src),
                    "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                    "-wp-timeout", "20", "-wp-par", "1", "-then", "-report",
                ],
                cwd=w,
            )
            rc2, out2, to2 = run_cmd(
                [
                    "frama-c", str(src),
                    "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                    "-wp-timeout", "20", "-wp-par", "1",
                    "-then", "-load-module", str(probe),
                ],
                cwd=w,
                env={"KS_QUERY": "A,D;D,A"},
            )
            txt1 = flat(out1)
            crash = is_crash(rc1, out1) or is_crash(rc2, out2)
            timeout = to1 or to2
            d_valid_report = bool(re.search(r"\[ Valid \] Assertion 'D'", txt1))
            o1_d = extract_probe_status(out2, 1, "D")
            o2_d = extract_probe_status(out2, 2, "D")
            order_consistent = o1_d is not None and o1_d == o2_d
            if role == "defect":
                sound = (
                    rc1 == 0
                    and rc2 == 0
                    and not d_valid_report
                    and order_consistent
                    and o1_d not in ("CValid", "CConsideredValid")
                )
            else:
                sound = (
                    rc1 == 0
                    and rc2 == 0
                    and order_consistent
                    and o1_d in ("CValid", "CConsideredValid", "CValidUnderHyp")
                )
            obs = f"report_D_valid={d_valid_report}, order1_D={o1_d}, order2_D={o2_d}"
            cases.append(make_case(cid, 212, role, max(rc1, rc2), crash, timeout, obs, sound))

        # ------------------------------------------------------------------ #
        # #213: classify_invalid_under_hyp (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid in (
            ("defect", "bug_classify_invalid_under_hyp.c", "213_classify_invalid_under_hyp"),
            ("control", "ctrl_classify_invalid_under_hyp.c", "213_classify_invalid_under_hyp_ctrl"),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                [
                    "frama-c", str(src),
                    "-eva", "-then", "-report", "-then", "-report-classify", "-report-exit",
                ],
                cwd=w,
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            if role == "defect":
                has_err = bool(re.search(r"\[ERROR:[^\]]*\] main_assert_P", txt))
                sound = has_err and rc != 0
                obs = f"rc={rc}, error_classified={has_err}"
            else:
                has_rev = bool(re.search(r"\[REVIEW:unclassified\.unknown\] main_assert_P", txt))
                sound = has_rev
                obs = f"rc={rc}, review_classified={has_rev}"
            cases.append(make_case(cid, 213, role, rc, crash, to, obs, sound))

        # ------------------------------------------------------------------ #
        # #214: callsite_fptr_proxy (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid in (
            ("defect", "bug_callsite_fptr_proxy.c", "214_callsite_fptr_proxy"),
            ("control", "ctrl_callsite_fptr_proxy.c", "214_callsite_fptr_proxy_ctrl"),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                [
                    "frama-c", str(src),
                    "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                    "-wp-timeout", "20", "-wp-par", "1", "-then", "-report",
                ],
                cwd=w,
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            pos_valid = bool(re.search(r"\[ Valid \] Pre-condition 'Pos'", txt))
            pos_unproved = bool(re.search(r"\[ - \] Pre-condition 'Pos'", txt))
            sound = rc == 0 and not pos_valid and pos_unproved
            obs = f"Pos_valid={pos_valid}, Pos_unproved={pos_unproved}"
            cases.append(make_case(cid, 214, role, rc, crash, to, obs, sound))

        # ------------------------------------------------------------------ #
        # #215: false_reachable_dead (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid, emits, query in (
            (
                "defect",
                "bug_false_reachable_dead.c",
                "215_false_reachable_dead",
                "1:pQ:T:;2:pQ:FAR:;1:pP:T:pU;2:pP:FAR:;1:pU:DK:",
                "pP,pQ,pU",
            ),
            (
                "control",
                "ctrl_false_reachable_dead.c",
                "215_false_reachable_dead_ctrl",
                "1:pP:T:;2:pP:FAR:",
                "pP",
            ),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                ["frama-c", str(src), "-load-module", str(probe), "-then", "-report"],
                cwd=w,
                env={"KS_EMITS": emits, "KS_QUERY": query},
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            p_stat = extract_probe_status(out, 1, "pP")
            dead_rep = bool(re.search(r"\[ Dead \] Assertion 'pP'", txt))
            bug_rep = bool(re.search(r"\[ Bug \] Assertion 'pP'", txt))
            unsound_rep = bool(re.search(r"\[ Unsound \] Assertion 'pP'", txt))
            if role == "defect":
                sound = rc == 0 and p_stat in ("CInvalid", "CInconsistent") and not dead_rep and (bug_rep or unsound_rep)
                obs = f"pP={p_stat}, dead_report={dead_rep}, bug_report={bug_rep}"
            else:
                sound = rc == 0 and p_stat == "CInconsistent" and unsound_rep
                obs = f"pP={p_stat}, unsound_report={unsound_rep}"
            cases.append(make_case(cid, 215, role, rc, crash, to, obs, sound))

        # ------------------------------------------------------------------ #
        # #222: ghost_builtin_write + ghost_asm_write + control
        # ------------------------------------------------------------------ #
        for role, fname, cid in (
            ("defect", "bug_ghost_builtin_write.c", "222_ghost_builtin_write"),
            ("control", "ctrl_ghost_builtin_write.c", "222_ghost_builtin_write_ctrl"),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                [
                    "frama-c", str(src), "-machdep", "gcc_x86_64",
                    "-wp", "-wp-cache", "none", "-wp-rte",
                    "-wp-prover", "alt-ergo,z3", "-wp-timeout", "20", "-wp-par", "1",
                    "-wp-fct", "main", "-then", "-report",
                ],
                cwd=w,
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            bad_use = "ghost:bad-use" in txt or "invalid user input" in txt
            x1_valid = bool(re.search(r"\[ Valid \] Assertion 'X1'", txt))
            rte_valid = bool(re.search(r"\[ Valid \] Assertion 'rte,division_by_zero'", txt))
            if role == "defect":
                sound = rc != 0 and bad_use and not x1_valid
                obs = f"rc={rc}, ghost_bad_use={bad_use}, X1_valid={x1_valid}"
            else:
                sound = rc == 0 and not bad_use and x1_valid and rte_valid
                obs = f"rc={rc}, X1_valid={x1_valid}, rte_valid={rte_valid}"
            cases.append(make_case(cid, 222, role, rc, crash, to, obs, sound))

        # #222 variant 2: ghost inline asm write / memory clobber
        cid = "222_ghost_asm_write"
        w = root_work / cid
        w.mkdir()
        rc, out, to = run_cmd(
            ["frama-c", str(repro_dir / "bug_ghost_asm_write.c"), "-machdep", "gcc_x86_64", "-eva", "-then", "-report"],
            cwd=w,
        )
        txt = flat(out)
        crash = is_crash(rc, out)
        bad_use = "ghost:bad-use" in txt or "invalid user input" in txt
        sound = rc != 0 and bad_use
        cases.append(make_case(cid, 222, "defect", rc, crash, to, f"rc={rc}, ghost_bad_use={bad_use}", sound))

        # ------------------------------------------------------------------ #
        # #223: ghost_nonterm_call (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid in (
            ("defect", "bug_ghost_nonterm_call.c", "223_ghost_nonterm_call"),
            ("control", "ctrl_ghost_nonterm_call.c", "223_ghost_nonterm_call_ctrl"),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                ["frama-c", str(src), "-machdep", "gcc_x86_64", "-eva", "-then", "-report"],
                cwd=w,
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            rejected = ("Ghost code breaks CFG" in txt or "ghost:bad-use" in txt) and "invalid user input" in txt
            nz_dead = bool(re.search(r"\[ Dead \] Assertion 'NZ'", txt))
            sound = rc != 0 and rejected and not nz_dead
            obs = f"rc={rc}, rejected={rejected}, NZ_dead={nz_dead}"
            cases.append(make_case(cid, 223, role, rc, crash, to, obs, sound))

        # ------------------------------------------------------------------ #
        # #224: reduc_nan_false (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid, use_reduc in (
            ("defect", "bug_reduc_nan_false.c", "224_reduc_nan_false", True),
            ("control", "ctrl_reduc_nan_false.c", "224_reduc_nan_false_ctrl", False),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            out_c = w / "out.c"
            cmd1 = ["frama-c", str(src), "-warn-special-float", "none", "-eva"]
            if use_reduc:
                cmd1 += ["-reduc", "-reduc-gen-annot", "all"]
            cmd1 += ["-then", "-print", "-no-unicode", "-ocode", str(out_c)]
            rc1, out1, to1 = run_cmd(cmd1, cwd=w)
            printed = out_c.read_text(encoding="utf-8", errors="replace") if out_c.exists() else ""
            rc2, out2, to2 = run_cmd(
                [
                    "frama-c", str(out_c),
                    "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                    "-wp-timeout", "20", "-wp-par", "1", "-wp-prop", "A3",
                ],
                cwd=w,
            ) if out_c.exists() else (1, "MISSING out.c", False)
            crash = is_crash(rc1, out1) or is_crash(rc2, out2)
            timeout = to1 or to2
            has_false = bool(re.search(r"assert\s+Reduc:\s*\\false;", flat(printed)))
            proved_zero = "Proved goals:    0 / 1" in out2 or bool(re.search(r"Proved goals:\s+0 / 1", out2))
            if role == "defect":
                sound = rc1 == 0 and rc2 == 0 and not has_false and proved_zero
            else:
                sound = rc1 == 0 and rc2 == 0 and ("Reduc" not in printed) and proved_zero
            obs = f"has_reduc_false={has_false}, wp_proved_0_of_1={proved_zero}"
            cases.append(make_case(cid, 224, role, max(rc1, rc2), crash, timeout, obs, sound))

        # ------------------------------------------------------------------ #
        # #225: reduc_float_bound_inward (standard + RTE + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid, use_reduc, prop_flag, bad_valid_re in (
            (
                "defect",
                "bug_reduc_float_bound_inward.c",
                "225_reduc_float_bound_inward",
                True,
                ["-wp-prop", "B1"],
                r"\[ Valid \] Check 'B1'",
            ),
            (
                "defect",
                "bug_reduc_float_bound_inward_rte.c",
                "225_reduc_float_bound_inward_rte",
                True,
                ["-wp-prop=Eva"],
                r"\[ Valid \] Assertion 'Eva,division_by_zero'",
            ),
            (
                "control",
                "ctrl_reduc_float_bound_inward.c",
                "225_reduc_float_bound_inward_ctrl",
                False,
                ["-wp-prop", "B1"],
                r"\[ Valid \] Check 'B1'",
            ),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            cmd = ["frama-c", str(src), "-eva"]
            if use_reduc:
                cmd += ["-reduc", "-reduc-gen-annot", "all"]
            cmd += [
                "-then", "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                *prop_flag, "-wp-timeout", "10", "-wp-par", "1",
                "-then", "-report", "-then", "-print", "-no-unicode",
            ]
            rc, out, to = run_cmd(cmd, cwd=w)
            txt = flat(out)
            crash = is_crash(rc, out)
            bad_valid = bool(re.search(bad_valid_re, txt))
            inward_333 = "x <= 0.333333333333;" in txt
            inward_1e308 = bool(re.search(r"big <= 1e\+308;", txt))
            sound = rc == 0 and not bad_valid and not inward_333 and not inward_1e308
            obs = f"unsound_valid={bad_valid}, inward_333={inward_333}, inward_1e308={inward_1e308}"
            cases.append(make_case(cid, 225, role, rc, crash, to, obs, sound))

        # ------------------------------------------------------------------ #
        # #226: reduc_congruence_negative (defect + control)
        # ------------------------------------------------------------------ #
        for role, fname, cid, prop_flag, bad_valid_re in (
            (
                "defect",
                "bug_reduc_congruence_negative.c",
                "226_reduc_congruence_negative",
                "-wp-prop=I1",
                r"\[ Valid \] Check 'I1'",
            ),
            (
                "control",
                "ctrl_reduc_congruence_negative.c",
                "226_reduc_congruence_negative_ctrl",
                "-wp-prop=P4",
                r"\[ Valid \] Check 'P4'",
            ),
        ):
            w = root_work / cid
            w.mkdir()
            src = repro_dir / fname
            rc, out, to = run_cmd(
                [
                    "frama-c", str(src), "-eva", "-reduc",
                    "-then", "-wp", "-wp-cache", "none", "-wp-prover", "alt-ergo",
                    "-wp-timeout", "10", "-wp-par", "1", prop_flag,
                    "-then", "-report", "-then", "-print", "-no-unicode",
                ],
                cwd=w,
            )
            txt = flat(out)
            crash = is_crash(rc, out)
            bad_valid = bool(re.search(bad_valid_re, txt))
            trunc_mod = "x % 4 == 1;" in txt
            floor_mod = "(x - 1) % 4 == 0;" in txt
            if role == "defect":
                sound = rc == 0 and not bad_valid and not trunc_mod and floor_mod
            else:
                sound = rc == 0 and not bad_valid
            obs = f"unsound_valid={bad_valid}, trunc_mod={trunc_mod}, floor_mod={floor_mod}"
            cases.append(make_case(cid, 226, role, rc, crash, to, obs, sound))

    return cases


def main() -> int:
    if len(sys.argv) != 3:
        print(f"Usage: {sys.argv[0]} <repro_dir> <out.json>", file=sys.stderr)
        return 2
    repro_dir = Path(sys.argv[1]).resolve()
    out_path = Path(sys.argv[2]).resolve()
    cases = run_all(repro_dir)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps({"cases": cases}, indent=2) + "\n", encoding="utf-8")
    defects = [c for c in cases if c["role"] == "defect"]
    controls = [c for c in cases if c["role"] == "control"]
    d_ok = sum(1 for c in defects if c["sound"])
    c_ok = sum(1 for c in controls if c["sound"])
    print(f"[kernelspec] defects sound: {d_ok}/{len(defects)}, controls sound: {c_ok}/{len(controls)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
