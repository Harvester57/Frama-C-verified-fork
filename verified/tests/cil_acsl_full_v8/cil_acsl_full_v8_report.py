#!/usr/bin/env python3
"""Drop-In v8b (CIL + CilTransform + ACSL Typing full wiring) verification runner.

Subcommands:
  check-composition <repo_root> <out.json>
  replay            <repo_root> <native|patched> <out.json>
  oracle-parity     <repo_root> <out.json>
  non-eva-check     <repo_root> <out.json>
  report            <repo_root> <run_dir> <out.json>
"""

from __future__ import annotations

import json
import os
import re
import subprocess
import sys
import tarfile
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any

SUBPATCHES: tuple[str, ...] = (
    "cil_core_full",
    "cil_transform_full",
    "acsl_typing_full",
)

EXPECTED_CORE_FOR_PATCH: dict[str, str] = {
    "cil_core_full": "Frama_c_verified_non_eva_cores.Cil_core_rocq",
    "cil_transform_full": "Frama_c_verified_non_eva_cores.Cil_transform_core_rocq",
    "acsl_typing_full": "Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq",
}

EXTRACTED_CORES: dict[str, tuple[str, str]] = {
    "Cil_core_rocq": (
        "cil-verified/rocq/extracted/cil_core_rocq.ml",
        "cil-verified/rocq/extracted/cil_core_rocq.mli",
    ),
    "Cil_transform_core_rocq": (
        "cil-transform-verified/rocq/extracted/cil_transform_core_rocq.ml",
        "cil-transform-verified/rocq/extracted/cil_transform_core_rocq.mli",
    ),
    "Acsl_typing_core_rocq": (
        "acsl-typing-verified/rocq/extracted/acsl_typing_core_rocq.ml",
        "acsl-typing-verified/rocq/extracted/acsl_typing_core_rocq.mli",
    ),
}

ALLOWED_PRIOR_ADDITIVE_FILES: set[str] = {
    "src/kernel/internals/typing/cabs2cil.ml",
    "src/kernel/services/ast_queries/cil.ml",
    "src/kernel/services/ast_queries/logic_typing.ml",
}

PRIOR_PATCH_DIRS: tuple[str, ...] = (
    "kernel_patch",
    "engine_patch",
    "non_eva_patch",
    "v4_patch",
    "v5_patch",
    "hptmap_kernel_patch",
    "v6_patch",
    "eva_ext_patch",
    "eva_core_v7_patch",
)

ALL_ISSUES: tuple[int, ...] = (
    203,
    204,
    205,
    206,
    207,
    208,
    209,
    241,
    242,
    246,
    247,
    248,
    249,
    250,
    251,
    252,
    253,
)

CORE_OF_ISSUE: dict[int, str] = {
    203: "Cil_core_rocq",
    204: "Cil_core_rocq",
    205: "Cil_core_rocq",
    206: "Cil_core_rocq",
    207: "Cil_core_rocq",
    208: "Cil_core_rocq",
    209: "Cil_core_rocq",
    241: "Acsl_typing_core_rocq",
    242: "Acsl_typing_core_rocq",
    246: "Cil_transform_core_rocq",
    247: "Cil_transform_core_rocq",
    248: "Cil_transform_core_rocq",
    249: "Cil_transform_core_rocq",
    250: "Cil_transform_core_rocq",
    251: "Cil_transform_core_rocq",
    252: "Cil_transform_core_rocq",
    253: "Cil_transform_core_rocq",
}

NON_EVA_CIL_ACSL_ISSUES: set[int] = {
    199,
    200,
    201,
    202,
    210,
    211,
    236,
    237,
    238,
    239,
    240,
    243,
    244,
    245,
    298,
}

CRASH_MARKERS: tuple[str, ...] = (
    "Unexpected error",
    "Fatal error",
    "Current source was:",
    "Plug-in kernel aborted: internal error",
    "Assert_failure",
    "Invalid_argument",
    "Stack overflow",
)


def parse_patch_files(patch_path: Path) -> list[str]:
    files: list[str] = []
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.append(line[6:].strip())
    return files


def check_extracted_hygiene(repo_root: Path) -> dict[str, dict[str, int]]:
    out: dict[str, dict[str, int]] = {}
    for name, (ml_rel, mli_rel) in EXTRACTED_CORES.items():
        ml_text = (repo_root / ml_rel).read_text(encoding="utf-8")
        mli_text = (repo_root / mli_rel).read_text(encoding="utf-8")
        out[name] = {
            "ml_lines": len(ml_text.splitlines()),
            "mli_lines": len(mli_text.splitlines()),
            "obj_magic": len(re.findall(r"\bObj\.magic\b", ml_text)),
            "assert_false": len(re.findall(r"\bassert\s+false\b", ml_text)),
            "phys_eq": len(re.findall(r"\s==\s", ml_text)),
            "mutable_ref": len(re.findall(r"\bref\b|:=", ml_text)),
        }
    return out


def cmd_check_composition(repo_root: Path, out_path: Path) -> int:
    patch_dir = repo_root / "dropin-integration" / "cil_acsl_full_v8_patch" / "patches"
    errors: list[str] = []
    subpatch_files: dict[str, list[str]] = {}
    seen: dict[str, str] = {}

    for sp in SUBPATCHES:
        p = patch_dir / f"{sp}.patch"
        if not p.exists():
            errors.append(f"missing patch {p}")
            continue
        files = parse_patch_files(p)
        subpatch_files[sp] = files
        if not files:
            errors.append(f"empty patch {sp}.patch")
        for f in files:
            if not f.startswith("src/kernel/"):
                errors.append(f"{sp}.patch touches file outside src/kernel/: {f}")
            if f.endswith("/dune") or f == "dune":
                errors.append(f"{sp}.patch touches dune file: {f}")
            if f in seen:
                errors.append(f"overlap between {seen[f]} and {sp}: {f}")
            seen[f] = sp
        text = p.read_text(encoding="utf-8")
        added_lines = [ln[1:] for ln in text.splitlines() if ln.startswith("+") and not ln.startswith("+++")]
        added_blob = "\n".join(added_lines)
        expected_mod = EXPECTED_CORE_FOR_PATCH[sp]
        if expected_mod not in added_blob:
            errors.append(f"{sp}.patch does not reference {expected_mod}")
        if re.search(r"ignore\s*\([^)]*_rocq", added_blob):
            errors.append(f"{sp}.patch contains dead ignore(..._rocq...)")

    layer_overlaps: dict[str, list[str]] = {}
    v8_files = set(seen.keys())
    for layer in PRIOR_PATCH_DIRS:
        ldir = repo_root / "dropin-integration" / layer
        if not ldir.exists():
            continue
        lfiles: set[str] = set()
        for pf in sorted(ldir.rglob("*.patch")):
            lfiles.update(parse_patch_files(pf))
        ov = sorted(v8_files & lfiles)
        if ov:
            layer_overlaps[layer] = ov
            for f in ov:
                if not (layer == "non_eva_patch" and f in ALLOWED_PRIOR_ADDITIVE_FILES):
                    errors.append(f"unexpected overlap with {layer}: {f}")

    hygiene = check_extracted_hygiene(repo_root)
    for cname, stats in hygiene.items():
        for k in ("obj_magic", "assert_false", "phys_eq", "mutable_ref"):
            if stats[k] != 0:
                errors.append(f"extracted hygiene failure in {cname}: {k}={stats[k]}")

    payload: dict[str, Any] = {
        "passed": len(errors) == 0,
        "errors": errors,
        "subpatch_count": len(SUBPATCHES),
        "total_touched_files": len(v8_files),
        "subpatch_files": subpatch_files,
        "layer_overlaps": layer_overlaps,
        "extracted_hygiene": hygiene,
    }
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return 0 if payload["passed"] else 1


@dataclass
class CmdResult:
    rc: int
    stdout: str
    stderr: str
    timed_out: bool = False

    @property
    def combined(self) -> str:
        return self.stdout + ("\n" if self.stdout and self.stderr else "") + self.stderr


def run_cmd(cmd: list[str], timeout: int = 60, cwd: Path | None = None) -> CmdResult:
    try:
        proc = subprocess.run(
            cmd,
            capture_output=True,
            text=True,
            timeout=timeout,
            cwd=str(cwd) if cwd is not None else None,
        )
        return CmdResult(rc=proc.returncode, stdout=proc.stdout, stderr=proc.stderr)
    except subprocess.TimeoutExpired as exc:
        out = (
            exc.stdout if isinstance(exc.stdout, str) else (exc.stdout.decode("utf-8", "replace") if exc.stdout else "")
        )
        err = (
            exc.stderr if isinstance(exc.stderr, str) else (exc.stderr.decode("utf-8", "replace") if exc.stderr else "")
        )
        return CmdResult(rc=124, stdout=out, stderr=err, timed_out=True)


def has_crash(res: CmdResult) -> bool:
    if res.timed_out:
        return True
    blob = res.combined
    return any(m in blob for m in CRASH_MARKERS)


def parse_eva_show_each(output: str) -> dict[str, str]:
    vals: dict[str, str] = {}
    for m in re.finditer(r"Frama_C_show_each_([A-Za-z0-9_]+):\s*(.+)", output):
        vals[m.group(1)] = m.group(2).strip()
    return vals


def parse_c_show(output: str) -> dict[str, str]:
    vals: dict[str, str] = {}
    for line in output.splitlines():
        m = re.match(r"^([A-Za-z0-9_]+)=(-?[0-9]+)$", line.strip())
        if m:
            vals[m.group(1)] = m.group(2)
    return vals


def eva_singleton_int(val: str | None) -> str | None:
    if val is None:
        return None
    m = re.fullmatch(r"\{\s*(-?[0-9]+)\s*\}", val.strip())
    return m.group(1) if m else None


def parse_wp_proved(output: str) -> tuple[int, int] | None:
    m = re.search(r"Proved goals:\s*(\d+)\s*/\s*(\d+)", output)
    if not m:
        return None
    return int(m.group(1)), int(m.group(2))


def count_eva_alarms(output: str) -> int:
    m = re.search(r"(\d+)\s+alarms?\s+generated by the analysis", output)
    return int(m.group(1)) if m else 0


def parse_eva_status_row(output: str, label: str) -> tuple[int, int, int, int] | None:
    m = re.search(
        rf"{re.escape(label)}\s+(\d+)\s+valid\s+(\d+)\s+unknown\s+(\d+)\s+invalid\s+(\d+)\s+total",
        output,
    )
    if not m:
        return None
    return int(m.group(1)), int(m.group(2)), int(m.group(3)), int(m.group(4))


def run_framac(args: list[str], timeout: int = 90) -> CmdResult:
    return run_cmd(["frama-c", *args], timeout=timeout)


def compile_and_run_c(compiler: str, src: Path, extra_flags: list[str]) -> tuple[CmdResult, CmdResult | None]:
    with tempfile.TemporaryDirectory(prefix="cil_v8_cc_") as td:
        exe = Path(td) / "prog"
        c_res = run_cmd([compiler, *extra_flags, str(src), "-o", str(exe)], timeout=30)
        if c_res.rc != 0:
            return c_res, None
        r_res = run_cmd([str(exe)], timeout=15)
        return c_res, r_res


def eval_case_203(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "203_const_subst_zero_fallback.c"
    cfile = rdir / "cil_core" / "203_const_subst_zero_fallback_ctl.c"
    d_res = run_framac(["-constfold", "-eva", str(dfile)])
    c_res = run_framac(["-constfold", "-eva", str(cfile)])
    dv = parse_eva_show_each(d_res.combined)
    cv = parse_eva_show_each(c_res.combined)
    d_alarms = count_eva_alarms(d_res.combined)
    if mode == "native":
        d_ok = (
            d_res.rc == 0
            and eva_singleton_int(dv.get("a")) == "0"
            and eva_singleton_int(dv.get("c")) == "0"
            and d_alarms == 0
        )
    else:
        d_ok = (
            d_res.rc == 0
            and eva_singleton_int(dv.get("a")) == "20"
            and eva_singleton_int(dv.get("c")) == "4"
            and d_alarms >= 1
        )
    c_ok = (
        c_res.rc == 0
        and eva_singleton_int(cv.get("a")) == "20"
        and eva_singleton_int(cv.get("c")) == "4"
        and count_eva_alarms(c_res.combined) == 0
    )
    return {
        "issue": 203,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_values": dv,
        "defect_alarms": d_alarms,
        "control_values": cv,
    }


def eval_case_204(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "204_const_subst_volatile.c"
    cfile = rdir / "cil_core" / "204_const_subst_volatile_ctl.c"
    d_res = run_framac(["-constfold", "-eva", str(dfile)])
    c_res = run_framac(["-constfold", "-eva", str(cfile)])
    dv = parse_eva_show_each(d_res.combined)
    cv = parse_eva_show_each(c_res.combined)
    h_val = dv.get("h", "")
    if mode == "native":
        d_ok = d_res.rc == 0 and eva_singleton_int(h_val) == "5"
    else:
        d_ok = d_res.rc == 0 and eva_singleton_int(h_val) != "5" and ".." in h_val
    c_ok = c_res.rc == 0 and eva_singleton_int(cv.get("h")) == "5"
    return {
        "issue": 204,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_205(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "205_desig_brace_reinit_stale.c"
    cfile = rdir / "cil_core" / "205_desig_brace_reinit_stale_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(d_res.combined).items()}
    cv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(c_res.combined).items()}
    if mode == "native":
        d_ok = d_res.rc == 0 and dv == {"g1b1": "5", "g2py": "4", "g3": "6", "l1b1": "5", "g1b0": "7"}
    else:
        d_ok = d_res.rc == 0 and dv == {"g1b1": "0", "g2py": "0", "g3": "0", "l1b1": "0", "g1b0": "7"}
    c_ok = c_res.rc == 0 and cv == {"g1b1": "5", "g2py": "4", "l1b1": "5", "g1b0": "7"}
    return {
        "issue": 205,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_206(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "206_union_multi_designator.c"
    cfile = rdir / "cil_core" / "206_union_multi_designator_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(d_res.combined).items()}
    cv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(c_res.combined).items()}
    if mode == "native":
        d_ok = d_res.rc != 0 and "Can initialize only one field for union" in d_res.combined
    else:
        d_ok = d_res.rc == 0 and dv == {"u": "16909060", "gc": "9"}
    c_ok = c_res.rc == 0 and cv == {"u": "16909060", "gc": "9"}
    return {
        "issue": 206,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_rc": d_res.rc,
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_207(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "207_sizeof_vla_call.c"
    cfile = rdir / "cil_core" / "207_sizeof_vla_call_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(d_res.combined).items()}
    cv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(c_res.combined).items()}
    if mode == "native":
        d_ok = d_res.rc != 0 and "Call to f in constant" in d_res.combined
    else:
        d_ok = d_res.rc == 0 and dv == {"s": "12", "calls": "1"}
    c_ok = c_res.rc == 0 and cv == {"s": "12", "t": "40", "calls": "1"}
    return {
        "issue": 207,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_rc": d_res.rc,
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_208(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "208_constexpr_lnot_logic.c"
    cfile = rdir / "cil_core" / "208_constexpr_lnot_logic_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(d_res.combined).items()}
    cv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(c_res.combined).items()}
    if mode == "native":
        d_ok = d_res.rc != 0 and "has effects" in d_res.combined
    else:
        d_ok = d_res.rc == 0 and dv == {"e": "0", "g": "1", "n": "1", "c": "1"}
    c_ok = c_res.rc == 0 and cv == {"e": "0", "g": "1", "n": "1", "c": "1"}
    return {
        "issue": 208,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_rc": d_res.rc,
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_209(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_core" / "209_packed_bitfield_layout.c"
    cfile = rdir / "cil_core" / "209_packed_bitfield_layout_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(d_res.combined).items()}
    cv = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(c_res.combined).items()}
    if mode == "native":
        d_ok = d_res.rc == 0 and dv == {
            "sz1": "2",
            "ob1": "1",
            "sz2": "2",
            "ob2": "1",
            "sz3": "6",
            "byte1": "7",
            "c3": "0",
        }
    else:
        d_ok = d_res.rc == 0 and dv == {
            "sz1": "5",
            "ob1": "4",
            "sz2": "9",
            "ob2": "8",
            "sz3": "5",
            "byte1": "0",
            "c3": "3",
        }
    c_ok = c_res.rc == 0 and cv == {
        "sz1": "5",
        "ob1": "4",
        "sz2": "9",
        "ob2": "8",
        "sz3": "6",
        "ob3": "1",
        "sz4": "2",
        "c4": "3",
    }
    return {
        "issue": 209,
        "core": "Cil_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_values": dv,
        "control_values": cv,
    }


def eval_case_241(rdir: Path, mode: str) -> dict[str, Any]:
    cfile = rdir / "acsl_typing" / "241_inductive_positivity_ite_xor_ctl.c"
    shapes = {
        "premise_pif": "/*@ inductive P1(integer x) { case c: \\forall integer y; (P1(y) ? \\false : \\true) ==> P1(y); } */\nint main(void){return 0;}\n",
        "premise_tif": "/*@ inductive P2(integer x) { case c: \\forall integer y; (P2(y) ? 0 : 1) == 1 ==> P2(y); } */\nint main(void){return 0;}\n",
        "concl_pif": "/*@ inductive P3(integer x) { case c: \\forall integer x; P3(0) ? P3(1) : P3(0); } */\nint main(void){return 0;}\n",
        "premise_xor": "/*@ inductive P4(integer x) { case c: \\forall integer y; (P4(y) ^^ \\true) ==> P4(y); } */\nint main(void){return 0;}\n",
    }
    shape_results: dict[str, dict[str, Any]] = {}
    crashed = False
    with tempfile.TemporaryDirectory(prefix="cil_v8_241_") as td:
        for sname, code in shapes.items():
            sf = Path(td) / f"{sname}.c"
            sf.write_text(code, encoding="utf-8")
            res = run_framac(["-print", str(sf)])
            crashed = crashed or has_crash(res)
            if mode == "native":
                ok = res.rc == 0
            else:
                ok = res.rc != 0 and "ill-formed inductive" in res.combined
            shape_results[sname] = {"rc": res.rc, "pass": ok}
    c_res = run_framac(["-print", str(cfile)])
    crashed = crashed or has_crash(c_res)
    d_ok = all(v["pass"] for v in shape_results.values())
    c_ok = c_res.rc == 0
    return {
        "issue": 241,
        "core": "Acsl_typing_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": crashed,
        "shapes": shape_results,
        "control_rc": c_res.rc,
    }


def eval_case_242(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "acsl_typing" / "242_ptr_minus_incompatible.c"
    cfile = rdir / "acsl_typing" / "242_ptr_minus_incompatible_ctl.c"
    d_res = run_framac(["-print", str(dfile)])
    c_res = run_framac(["-print", str(cfile)])
    if mode == "native":
        d_ok = d_res.rc == 0 and "(int *)q" in d_res.combined
    else:
        d_ok = d_res.rc != 0 and "invalid operands to binary" in d_res.combined
    c_ok = c_res.rc == 0
    return {
        "issue": 242,
        "core": "Acsl_typing_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_rc": d_res.rc,
        "control_rc": c_res.rc,
    }


def eval_case_246(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "246_ulevel_residual_loopentry.c"
    cfile = rdir / "cil_transform" / "246_ulevel_residual_loopentry_ctl.c"
    d_res = run_framac(["-ulevel", "2", "-wp", "-wp-cache", "none", "-wp-timeout", "3", str(dfile)])
    c_res = run_framac(["-ulevel", "2", "-wp", "-wp-cache", "none", "-wp-timeout", "5", str(cfile)])
    dp = parse_wp_proved(d_res.combined)
    cp = parse_wp_proved(c_res.combined)
    if mode == "native":
        d_ok = d_res.rc == 0 and dp is not None and dp[0] == dp[1] and dp[1] > 0
    else:
        d_ok = d_res.rc == 0 and dp is not None and dp[0] < dp[1]
    c_ok = c_res.rc == 0 and cp is not None and cp[0] == cp[1] and cp[1] > 0
    return {
        "issue": 246,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_wp": dp,
        "control_wp": cp,
    }


def eval_case_247(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "247_inline_pre_label.c"
    cfile = rdir / "cil_transform" / "247_inline_pre_label_ctl.c"
    d_res = run_framac(["-inline-calls", "f", "-eva", str(dfile)])
    c_res = run_framac(["-inline-calls", "f", "-eva", str(cfile)])
    da = parse_eva_status_row(d_res.combined, "Assertions")
    ca = parse_eva_status_row(c_res.combined, "Assertions")
    if mode == "native":
        d_ok = d_res.rc == 0 and da is not None and da[0] >= 1 and da[2] == 0
    else:
        d_ok = d_res.rc == 0 and da is not None and da[2] >= 1
    c_ok = c_res.rc == 0 and ca is not None and ca[0] >= 1 and ca[1] == 0 and ca[2] == 0
    return {
        "issue": 247,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_assertions": da,
        "control_assertions": ca,
    }


def eval_case_248(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "248_special_float_negated_requires.c"
    cfile = rdir / "cil_transform" / "248_special_float_negated_requires_ctl.c"
    d_res = run_framac(["-eva", str(dfile)])
    c_res = run_framac(["-eva", str(cfile)])
    dp = parse_eva_status_row(d_res.combined, "Preconditions")
    cp = parse_eva_status_row(c_res.combined, "Preconditions")
    if mode == "native":
        d_ok = d_res.rc == 0 and dp is not None and dp[0] >= 1 and dp[2] == 0
    else:
        d_ok = d_res.rc == 0 and dp is not None and dp[2] >= 1
    c_ok = c_res.rc == 0 and cp is not None and cp[0] >= 1 and cp[1] == 0 and cp[2] == 0
    return {
        "issue": 248,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_preconditions": dp,
        "control_preconditions": cp,
    }


def eval_case_249(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "249_special_float_merge_assigns.c"
    cfile = rdir / "cil_transform" / "249_special_float_merge_assigns_ctl.c"
    d_res = run_framac(["-wp", "-wp-cache", "none", "-wp-timeout", "3", str(dfile)])
    c_res = run_framac(["-wp", "-wp-cache", "none", "-wp-timeout", "5", str(cfile)])
    dp = parse_wp_proved(d_res.combined)
    cp = parse_wp_proved(c_res.combined)
    if mode == "native":
        d_ok = d_res.rc == 0 and dp is not None and dp[0] == dp[1] and dp[1] > 0
    else:
        d_ok = d_res.rc == 0 and dp is not None and dp[0] < dp[1]
    c_ok = c_res.rc == 0 and cp is not None and cp[0] == cp[1] and cp[1] > 0
    return {
        "issue": 249,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_res) or has_crash(c_res),
        "defect_wp": dp,
        "control_wp": cp,
    }


def eval_case_250(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "250_ulevel_invariant_residual_only.c"
    cfile = rdir / "cil_transform" / "250_ulevel_invariant_residual_only_ctl.c"
    d_eva = run_framac(["-ulevel", "2", "-eva", str(dfile)])
    c_eva = run_framac(["-ulevel", "2", "-eva", str(cfile)])
    d_wp = run_framac(["-ulevel", "2", "-wp", "-wp-cache", "none", "-wp-timeout", "3", str(dfile)])
    c_wp = run_framac(["-ulevel", "2", "-wp", "-wp-cache", "none", "-wp-timeout", "5", str(cfile)])
    da = parse_eva_status_row(d_eva.combined, "Assertions")
    ca = parse_eva_status_row(c_eva.combined, "Assertions")
    dwp = parse_wp_proved(d_wp.combined)
    cwp = parse_wp_proved(c_wp.combined)
    if mode == "native":
        d_ok = (
            d_eva.rc == 0
            and da is not None
            and da[2] == 0
            and d_wp.rc == 0
            and dwp is not None
            and dwp[0] == dwp[1]
            and dwp[1] > 0
        )
    else:
        d_ok = d_eva.rc == 0 and da is not None and da[2] >= 1 and d_wp.rc == 0 and dwp is not None and dwp[0] < dwp[1]
    c_ok = (
        c_eva.rc == 0
        and ca is not None
        and ca[2] == 0
        and count_eva_alarms(c_eva.combined) == 0
        and c_wp.rc == 0
        and cwp is not None
        and cwp[0] == cwp[1]
        and cwp[1] > 0
    )
    return {
        "issue": 250,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_eva) or has_crash(c_eva) or has_crash(d_wp) or has_crash(c_wp),
        "defect_assertions": da,
        "control_assertions": ca,
        "defect_wp": dwp,
        "control_wp": cwp,
    }


def eval_case_251(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "251_ulevel_copy_name_capture.c"
    cfile = rdir / "cil_transform" / "251_ulevel_copy_name_capture_ctl.c"
    crashed = False
    with tempfile.TemporaryDirectory(prefix="cil_v8_251_") as td:
        do_c = Path(td) / "d_out.c"
        co_c = Path(td) / "c_out.c"
        d_fc = run_framac(["-ulevel", "3", "-print", "-ocode", str(do_c), str(dfile)])
        c_fc = run_framac(["-ulevel", "3", "-print", "-ocode", str(co_c), str(cfile)])
        crashed = has_crash(d_fc) or has_crash(c_fc)
        d_cc, d_run = compile_and_run_c("gcc", do_c, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"])
        c_cc, c_run = compile_and_run_c("gcc", co_c, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"])
        d_out = d_run.stdout.strip() if d_run else ""
        c_out = c_run.stdout.strip() if c_run else ""
    if mode == "native":
        d_ok = d_fc.rc == 0 and d_cc.rc == 0 and d_out != "6303"
    else:
        d_ok = d_fc.rc == 0 and d_cc.rc == 0 and d_out == "6303"
    c_ok = c_fc.rc == 0 and c_cc.rc == 0 and c_out == "6303"
    return {
        "issue": 251,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": crashed,
        "defect_stdout": d_out,
        "control_stdout": c_out,
    }


def eval_case_252(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "252_ulevel_goto_loop_label.c"
    cfile = rdir / "cil_transform" / "252_ulevel_goto_loop_label_ctl.c"
    crashed = False
    with tempfile.TemporaryDirectory(prefix="cil_v8_252_") as td:
        do_c = Path(td) / "d_out.c"
        co_c = Path(td) / "c_out.c"
        d_fc = run_framac(["-ulevel", "3", "-print", "-ocode", str(do_c), str(dfile)])
        c_fc = run_framac(["-ulevel", "3", "-print", "-ocode", str(co_c), str(cfile)])
        crashed = has_crash(d_fc) or has_crash(c_fc)
        d_printed = do_c.read_text(encoding="utf-8") if do_c.exists() else ""
        d_cc, d_run = compile_and_run_c("gcc", do_c, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"])
        c_cc, c_run = compile_and_run_c("gcc", co_c, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"])
        d_out = d_run.stdout.strip() if d_run else ""
        c_out = c_run.stdout.strip() if c_run else ""
    if mode == "native":
        d_ok = ("Cannot find label for target of goto" in d_fc.combined and d_fc.rc != 0) or (
            "__invalid_label" in d_printed and d_cc.rc != 0
        )
        # Native #252 itself triggers Frama-C's dangling-label internal error; do not flag as runner crash.
        crashed = has_crash(c_fc)
    else:
        d_ok = d_fc.rc == 0 and "__invalid_label" not in d_printed and d_cc.rc == 0 and d_out == "5 7"
    c_ok = c_fc.rc == 0 and c_cc.rc == 0 and c_out == "5 7"
    return {
        "issue": 252,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": crashed,
        "defect_fc_rc": d_fc.rc,
        "defect_cc_rc": d_cc.rc,
        "defect_stdout": d_out,
        "control_stdout": c_out,
    }


def eval_case_253(rdir: Path, mode: str) -> dict[str, Any]:
    dfile = rdir / "cil_transform" / "253_inline_requires_dropped.c"
    cfile = rdir / "cil_transform" / "253_inline_requires_dropped_ctl.c"
    d_eva = run_framac(["-inline-calls", "dv", str(dfile), "-eva", "-then", "-report"])
    c_eva = run_framac(["-inline-calls", "dv", str(cfile), "-eva", "-then", "-report"])
    d_wp = run_framac(["-inline-calls", "dv", "-wp", "-wp-cache", "none", "-wp-timeout", "3", str(dfile)])
    c_wp = run_framac(["-inline-calls", "dv", "-wp", "-wp-cache", "none", "-wp-timeout", "5", str(cfile)])
    da = parse_eva_status_row(d_eva.combined, "Assertions")
    ca = parse_eva_status_row(c_eva.combined, "Assertions")
    dwp = parse_wp_proved(d_wp.combined)
    cwp = parse_wp_proved(c_wp.combined)
    if mode == "native":
        d_ok = (
            d_eva.rc == 0
            and da is not None
            and da[2] == 0
            and "100% of the logical properties reached have been proven" in d_eva.combined
            and d_wp.rc == 0
            and dwp is not None
            and dwp[0] == dwp[1]
            and dwp[1] > 0
        )
    else:
        d_ok = (
            d_eva.rc == 0
            and da is not None
            and da[2] >= 1
            and "100% of the logical properties reached have been proven" not in d_eva.combined
            and d_wp.rc == 0
            and dwp is not None
            and dwp[0] < dwp[1]
        )
    c_ok = (
        c_eva.rc == 0
        and ca is not None
        and ca[2] == 0
        and "100% of the logical properties reached have been proven" in c_eva.combined
        and c_wp.rc == 0
        and cwp is not None
        and cwp[0] == cwp[1]
        and cwp[1] > 0
    )
    return {
        "issue": 253,
        "core": "Cil_transform_core_rocq",
        "defect_pass": d_ok,
        "control_pass": c_ok,
        "crash": has_crash(d_eva) or has_crash(c_eva) or has_crash(d_wp) or has_crash(c_wp),
        "defect_assertions": da,
        "control_assertions": ca,
        "defect_wp": dwp,
        "control_wp": cwp,
    }


EVALUATORS = {
    203: eval_case_203,
    204: eval_case_204,
    205: eval_case_205,
    206: eval_case_206,
    207: eval_case_207,
    208: eval_case_208,
    209: eval_case_209,
    241: eval_case_241,
    242: eval_case_242,
    246: eval_case_246,
    247: eval_case_247,
    248: eval_case_248,
    249: eval_case_249,
    250: eval_case_250,
    251: eval_case_251,
    252: eval_case_252,
    253: eval_case_253,
}


def cmd_replay(repo_root: Path, mode: str, out_path: Path) -> int:
    rdir = repo_root / "dropin-integration" / "cil_acsl_full_v8_patch" / "reproducers"
    results: list[dict[str, Any]] = []
    for issue in ALL_ISSUES:
        res = EVALUATORS[issue](rdir, mode)
        results.append(res)
    defects_ok = sum(1 for r in results if r["defect_pass"])
    controls_ok = sum(1 for r in results if r["control_pass"])
    crashes = sum(1 for r in results if r["crash"])
    all_passed = defects_ok == len(ALL_ISSUES) and controls_ok == len(ALL_ISSUES) and crashes == 0
    payload: dict[str, Any] = {
        "mode": mode,
        "total_cases": len(ALL_ISSUES),
        "reproduced" if mode == "native" else "fixed": defects_ok,
        "controls_passed": controls_ok,
        "crashes": crashes,
        "all_passed": all_passed,
        "cases": results,
    }
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return 0 if all_passed else 1


def cmd_oracle_parity(repo_root: Path, out_path: Path) -> int:
    """4-way C99 oracle parity (gcc, clang, frama-c -eva, frama-c -constfold -eva)
    on #205-#209 plus -print -ocode compile-and-run checks on #251-#252."""
    rdir = repo_root / "dropin-integration" / "cil_acsl_full_v8_patch" / "reproducers"
    four_way_cases = [
        (205, rdir / "cil_core" / "205_desig_brace_reinit_stale.c", ["-std=c99"]),
        (206, rdir / "cil_core" / "206_union_multi_designator.c", ["-std=c99", "-pedantic"]),
        (207, rdir / "cil_core" / "207_sizeof_vla_call.c", ["-std=c99"]),
        (208, rdir / "cil_core" / "208_constexpr_lnot_logic.c", ["-std=c99", "-pedantic-errors"]),
        (209, rdir / "cil_core" / "209_packed_bitfield_layout.c", ["-std=c99"]),
    ]
    four_way_results: list[dict[str, Any]] = []
    for issue, src, flags in four_way_cases:
        gcc_cc, gcc_run = compile_and_run_c("gcc", src, flags)
        clang_cc, clang_run = compile_and_run_c("clang", src, flags)
        fc_eva = run_framac(["-eva", str(src)])
        fc_cf = run_framac(["-constfold", "-eva", str(src)])
        gcc_vals = parse_c_show(gcc_run.stdout) if gcc_run else {}
        clang_vals = parse_c_show(clang_run.stdout) if clang_run else {}
        eva_vals = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(fc_eva.combined).items()}
        cf_vals = {k: eva_singleton_int(v) for k, v in parse_eva_show_each(fc_cf.combined).items()}
        parity = (
            gcc_cc.rc == 0
            and clang_cc.rc == 0
            and gcc_run is not None
            and gcc_run.rc == 0
            and clang_run is not None
            and clang_run.rc == 0
            and fc_eva.rc == 0
            and fc_cf.rc == 0
            and len(gcc_vals) > 0
            and gcc_vals == clang_vals == eva_vals == cf_vals
        )
        four_way_results.append(
            {
                "issue": issue,
                "passed": parity,
                "gcc": gcc_vals,
                "clang": clang_vals,
                "framac_eva": eva_vals,
                "framac_constfold_eva": cf_vals,
            }
        )

    print_cases = [
        (251, rdir / "cil_transform" / "251_ulevel_copy_name_capture.c"),
        (252, rdir / "cil_transform" / "252_ulevel_goto_loop_label.c"),
    ]
    print_results: list[dict[str, Any]] = []
    for issue, src in print_cases:
        orig_gcc_cc, orig_gcc_run = compile_and_run_c("gcc", src, ["-std=c99", "-Wall", "-Werror"])
        orig_clang_cc, orig_clang_run = compile_and_run_c("clang", src, ["-std=c99", "-Wall", "-Werror"])
        with tempfile.TemporaryDirectory(prefix=f"cil_v8_ocode_{issue}_") as td:
            ocode = Path(td) / f"printed_{issue}.c"
            fc_res = run_framac(["-ulevel", "3", "-print", "-ocode", str(ocode), str(src)])
            printed_text = ocode.read_text(encoding="utf-8") if ocode.exists() else ""
            p_gcc_cc, p_gcc_run = compile_and_run_c("gcc", ocode, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"])
            p_clang_cc, p_clang_run = compile_and_run_c(
                "clang", ocode, ["-std=c99", "-Wall", "-Werror", "-Wno-unused-label"]
            )
        o_gcc = orig_gcc_run.stdout.strip() if orig_gcc_run else ""
        o_clang = orig_clang_run.stdout.strip() if orig_clang_run else ""
        p_gcc = p_gcc_run.stdout.strip() if p_gcc_run else ""
        p_clang = p_clang_run.stdout.strip() if p_clang_run else ""
        ok = (
            orig_gcc_cc.rc == 0
            and orig_clang_cc.rc == 0
            and fc_res.rc == 0
            and "__invalid_label" not in printed_text
            and p_gcc_cc.rc == 0
            and p_clang_cc.rc == 0
            and len(o_gcc) > 0
            and o_gcc == o_clang == p_gcc == p_clang
        )
        print_results.append(
            {
                "issue": issue,
                "passed": ok,
                "orig_gcc": o_gcc,
                "orig_clang": o_clang,
                "printed_gcc": p_gcc,
                "printed_clang": p_clang,
                "printed_gcc_stderr": p_gcc_cc.stderr.strip()[:400],
                "printed_clang_stderr": p_clang_cc.stderr.strip()[:400],
            }
        )

    all_passed = all(r["passed"] for r in four_way_results) and all(r["passed"] for r in print_results)
    payload: dict[str, Any] = {
        "passed": all_passed,
        "four_way_c99": four_way_results,
        "ulevel_print_compile_run": print_results,
    }
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return 0 if all_passed else 1


def cmd_non_eva_check(repo_root: Path, out_path: Path) -> int:
    """Replay existing non_eva_patch CIL/ACSL cases (#199-#202, #210-#211,
    #236-#240, #243-#245, #298) and verify 100% pass with 0 regressions."""
    script = repo_root / "dropin-integration" / "non_eva_patch" / "non_eva_report.py"
    with tempfile.TemporaryDirectory(prefix="cil_v8_noneva_") as td:
        tmp_out = Path(td) / "non_eva_replay.json"
        res = run_cmd([sys.executable, str(script), "replay", str(repo_root), str(tmp_out)], timeout=300)
        if not tmp_out.exists():
            payload: dict[str, Any] = {"passed": False, "error": res.combined[-500:]}
            out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
            return 1
        data = json.loads(tmp_out.read_text(encoding="utf-8"))
    # non_eva_report.py replay writes a dict with key "cases" (or list)
    cases = data.get("cases", data) if isinstance(data, dict) else data
    cil_acsl_cases: list[dict[str, Any]] = []
    seen_issues: set[int] = set()
    failures: list[str] = []
    for c in cases:
        raw_issue = c.get("issue")
        issue_int: int | None = int(raw_issue) if isinstance(raw_issue, int) else None
        subsys = str(c.get("subsystem", "")).lower()
        if (issue_int is not None and issue_int in NON_EVA_CIL_ACSL_ISSUES) or subsys in ("cil", "acsl"):
            if issue_int is not None and issue_int in NON_EVA_CIL_ACSL_ISSUES:
                seen_issues.add(issue_int)
            role = str(c.get("role", ""))
            passed = (
                bool(c.get("sound", False)) and not bool(c.get("crash", False)) and not bool(c.get("timeout", False))
            )
            if not passed:
                failures.append(f"{c.get('id')} (#{issue_int}): sound={c.get('sound')} crash={c.get('crash')}")
            cil_acsl_cases.append(
                {
                    "id": c.get("id"),
                    "subsystem": subsys,
                    "issue": issue_int,
                    "role": role,
                    "passed": passed,
                }
            )
    missing_issues = sorted(NON_EVA_CIL_ACSL_ISSUES - seen_issues)
    all_passed = len(failures) == 0 and len(missing_issues) == 0 and len(cil_acsl_cases) > 0
    payload = {
        "passed": all_passed,
        "checked_cases": len(cil_acsl_cases),
        "issues_covered": sorted(seen_issues),
        "missing_issues": missing_issues,
        "failures": failures,
        "cases": cil_acsl_cases,
    }
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return 0 if all_passed else 1


def extract_ptests_map(tgz_path: Path) -> dict[str, dict[str, bytes]]:
    """Map '<suite>/<test_stem>' -> {'res': bytes, 'err': bytes}."""
    tests: dict[str, dict[str, bytes]] = {}
    with tarfile.open(tgz_path, "r:gz") as tf:
        for m in tf.getmembers():
            if not m.isfile():
                continue
            name = m.name.lstrip("./")
            if name.startswith("_build/default/"):
                name = name[len("_build/default/") :]
            # Pattern: <suite>/result[/<cfg>]/<stem>.res.log or .err.log
            mm = re.match(r"^(.*)/result(?:/[^/]+)?/([^/]+)\.(res|err)\.log$", name)
            if not mm:
                continue
            suite, stem, kind = mm.group(1), mm.group(2), mm.group(3)
            key = f"{suite}/{stem}"
            fobj = tf.extractfile(m)
            data = fobj.read() if fobj is not None else b""
            tests.setdefault(key, {})[kind] = data
    return tests


def compare_ptests(native_tgz: Path, patched_tgz: Path, class_path: Path) -> dict[str, Any]:
    native_map = extract_ptests_map(native_tgz)
    patched_map = extract_ptests_map(patched_tgz)
    sys.path.insert(0, str(class_path.resolve().parents[1]))
    import ptests_allowlist  # the allowlist of this layer's stack, read from the generated classification files

    classification: dict[str, dict[str, str]] = ptests_allowlist.allowlist(class_path.parent.name, class_path.resolve().parents[1])

    all_keys = sorted(set(native_map.keys()) | set(patched_map.keys()))
    identical = 0
    soundness_fixes = 0
    precision_diffs = 0
    unexpected: list[str] = []
    by_suite: dict[str, dict[str, int]] = {}
    diff_details: dict[str, dict[str, str]] = {}

    for key in all_keys:
        suite = key.rsplit("/", 1)[0]
        sb = by_suite.setdefault(
            suite,
            {"total": 0, "identical": 0, "soundness_fix": 0, "precision": 0, "unexpected": 0},
        )
        sb["total"] += 1
        n_entry = native_map.get(key)
        p_entry = patched_map.get(key)
        if n_entry == p_entry:
            identical += 1
            sb["identical"] += 1
            continue
        cls = classification.get(key)
        if cls and cls.get("category") == "soundness_fix":
            soundness_fixes += 1
            sb["soundness_fix"] += 1
            diff_details[key] = cls
        elif cls and cls.get("category") == "precision":
            precision_diffs += 1
            sb["precision"] += 1
            diff_details[key] = cls
        else:
            unexpected.append(key)
            sb["unexpected"] += 1
            diff_details[key] = {"category": "unexpected", "reason": "unclassified diff"}

    return {
        "total": len(all_keys),
        "identical": identical,
        "differing": len(all_keys) - identical,
        "soundness_fixes": soundness_fixes,
        "precision_diffs": precision_diffs,
        "unexpected": unexpected,
        "unexpected_count": len(unexpected),
        "by_suite": by_suite,
        "diff_details": diff_details,
    }


def cmd_report(repo_root: Path, run_dir: Path, out_path: Path) -> int:
    comp = json.loads((run_dir / "composition.json").read_text(encoding="utf-8"))
    native_rep = json.loads((run_dir / "native_replay.json").read_text(encoding="utf-8"))
    patched_rep = json.loads((run_dir / "patched_replay.json").read_text(encoding="utf-8"))
    oracle = json.loads((run_dir / "oracle_parity.json").read_text(encoding="utf-8"))
    non_eva = json.loads((run_dir / "non_eva_check.json").read_text(encoding="utf-8"))

    build_sec_file = run_dir / "build_seconds.txt"
    build_seconds = float(build_sec_file.read_text(encoding="utf-8").strip()) if build_sec_file.exists() else 0.0

    class_path = repo_root / "dropin-integration" / "cil_acsl_full_v8_patch" / "ptests_classification.json"
    ptests = compare_ptests(run_dir / "native-results.tgz", run_dir / "patched-results.tgz", class_path)

    per_core: dict[str, dict[str, int]] = {}
    for case in patched_rep["cases"]:
        c = case["core"]
        entry = per_core.setdefault(c, {"total": 0, "fixed": 0, "controls_ok": 0})
        entry["total"] += 1
        if case["defect_pass"]:
            entry["fixed"] += 1
        if case["control_pass"]:
            entry["controls_ok"] += 1

    passed = (
        bool(comp["passed"])
        and bool(native_rep["all_passed"])
        and bool(patched_rep["all_passed"])
        and bool(oracle["passed"])
        and bool(non_eva["passed"])
        and ptests["unexpected_count"] == 0
        and ptests["total"] > 0
    )

    payload: dict[str, Any] = {
        "passed": passed,
        "stack_core_count": 46,
        "issues_targeted": list(ALL_ISSUES),
        "issues_fixed_count": patched_rep["fixed"],
        "controls_passed_count": patched_rep["controls_passed"],
        "crashes": patched_rep["crashes"],
        "build_seconds": build_seconds,
        "composition": comp,
        "per_core": per_core,
        "native_replay": {
            "total_cases": native_rep["total_cases"],
            "reproduced": native_rep["reproduced"],
            "controls_passed": native_rep["controls_passed"],
            "crashes": native_rep["crashes"],
            "all_passed": native_rep["all_passed"],
        },
        "patched_replay": {
            "total_cases": patched_rep["total_cases"],
            "fixed": patched_rep["fixed"],
            "controls_passed": patched_rep["controls_passed"],
            "crashes": patched_rep["crashes"],
            "all_passed": patched_rep["all_passed"],
        },
        "oracle_parity": oracle,
        "non_eva_nonregression": non_eva,
        "ptests": ptests,
        "cases": patched_rep["cases"],
    }
    out_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return 0 if passed else 1


def main(argv: list[str]) -> int:
    if len(argv) < 2:
        print("usage: cil_acsl_full_v8_report.py <subcommand> ...", file=sys.stderr)
        return 2
    sub = argv[1]
    if sub == "check-composition" and len(argv) == 4:
        return cmd_check_composition(Path(argv[2]), Path(argv[3]))
    if sub == "replay" and len(argv) == 5:
        return cmd_replay(Path(argv[2]), argv[3], Path(argv[4]))
    if sub == "oracle-parity" and len(argv) == 4:
        return cmd_oracle_parity(Path(argv[2]), Path(argv[3]))
    if sub == "non-eva-check" and len(argv) == 4:
        return cmd_non_eva_check(Path(argv[2]), Path(argv[3]))
    if sub == "report" and len(argv) == 5:
        return cmd_report(Path(argv[2]), Path(argv[3]), Path(argv[4]))
    print(f"invalid arguments for subcommand {sub}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    os.environ.setdefault("PYTHONIOENCODING", "utf-8")
    raise SystemExit(main(sys.argv))
