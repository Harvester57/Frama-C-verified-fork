#!/usr/bin/env python3
"""Offline validation, replay, ptests comparison, and report generator for
dropin-integration/wp_full_v8_patch/ (Drop-In v8a: wiring all 45 remaining
unwired live defects from WpQed_core, WpVc_core, and WpRegionWhy3_core on top
of the 46-core Frama-C 35.0~~dev stack).
"""

from __future__ import annotations

import csv
import io
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from typing import Any

WP_V8_SUBPATCHES = [
    "wp_qed_full",
    "wp_vc_full",
    "wp_region_memval",
    "alias_full",
]

ALLOWED_PREFIXES = (
    "src/lib/qed/",
    "plugins/wp/",
    "plugins/region/",
    "plugins/alias/",
)

# Files in preceding non_eva_patch and v4_patch layers that wp_full_v8_patch
# explicitly composes on top of additively.
ALLOWED_NON_EVA_ADDITIVE = {
    "plugins/wp/share/why3/frama_c_wp/cfloat.mlw",
    "plugins/wp/src/Cfloat.ml",
    "plugins/wp/src/cfgWP.ml",
}

ALLOWED_V4_ADDITIVE = {
    "src/lib/qed/dune",
    "plugins/wp/src/Cfloat.ml",
    "plugins/wp/src/cfgCalculus.ml",
    "plugins/wp/src/cfgInfos.ml",
}

EXPECTED_ISSUES = sorted(
    [
        154,
        155,
        156,
        157,
        158,
        159,
        160,
        161,
        163,
        *range(166, 180),
        219,
        220,
        227,
        228,
        229,
        230,
        234,
        *range(283, 298),
    ]
)

# A case under this name is fixed by upstream Frama-C's own code, which the patch carries
# unchanged: no extracted function is called. It is counted apart from the three cores.
UPSTREAM_FIX = "upstream_fix"

WP_BASE_FLAGS = [
    "-no-unicode",
    "-wp",
    "-wp-cache",
    "none",
    "-wp-timeout",
    "10",
]


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    v8_dir = root / "dropin-integration" / "wp_full_v8_patch"
    patches_dir = v8_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_v8: set[str] = set()
    errors: list[str] = []

    for sub in WP_V8_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        fs = patch_touched_files(p)
        if not fs:
            errors.append(f"empty patch: {p}")
        overlap = all_v8 & fs
        if overlap:
            errors.append(f"overlap between wp_full_v8 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if not f.startswith(ALLOWED_PREFIXES):
                errors.append(f"sub-patch {sub} touches file outside allowed WP/Qed/Region/Alias roots: {f}")
        all_v8 |= fs
        subpatch_files[sub] = sorted(fs)

    other_layers: dict[str, list[pathlib.Path]] = {
        "kernel_patch": [root / "dropin-integration/kernel_patch/verified-kernel.patch"],
        "engine_patch": [root / "dropin-integration/engine_patch/verified-engine.patch"],
        "non_eva_patch": [root / "dropin-integration/non_eva_patch/verified-non-eva.patch"],
        "v4_patch": sorted((root / "dropin-integration/v4_patch/patches").glob("*.patch")),
        "v5_patch": sorted((root / "dropin-integration/v5_patch/patches").glob("*.patch")),
        "hptmap_kernel_patch": sorted((root / "dropin-integration/hptmap_kernel_patch/patches").glob("*.patch")),
        "v6_patch": sorted((root / "dropin-integration/v6_patch/patches").glob("*.patch")),
        "eva_ext_patch": sorted((root / "dropin-integration/eva_ext_patch/patches").glob("*.patch")),
        "eva_core_v7_patch": sorted((root / "dropin-integration/eva_core_v7_patch/patches").glob("*.patch")),
    }
    overlaps: dict[str, list[str]] = {}
    for layer, paths in other_layers.items():
        layer_files: set[str] = set()
        for lp in paths:
            if lp.exists():
                layer_files |= patch_touched_files(lp)
        ov = sorted(all_v8 & layer_files)
        if layer == "non_eva_patch":
            unexpected = sorted(set(ov) - ALLOWED_NON_EVA_ADDITIVE)
            if unexpected:
                errors.append(f"unexpected overlap with non_eva_patch: {unexpected}")
        elif layer == "v4_patch":
            unexpected = sorted(set(ov) - ALLOWED_V4_ADDITIVE)
            if unexpected:
                errors.append(f"unexpected overlap with v4_patch: {unexpected}")
        elif ov:
            errors.append(f"overlap with {layer}: {ov}")
        overlaps[layer] = ov

    result = {
        "passed": len(errors) == 0,
        "subpatch_count": len(WP_V8_SUBPATCHES),
        "total_patched_files": len(all_v8),
        "subpatch_files": subpatch_files,
        "layer_overlaps": overlaps,
        "errors": errors,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    return 0


def _run(
    cmd: list[str],
    cwd: pathlib.Path,
    timeout: int = 45,
    env: dict[str, str] | None = None,
) -> tuple[int, str, bool]:
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
            env=env,
            capture_output=True,
            text=True,
            timeout=timeout,
        )
        return proc.returncode, proc.stdout + proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        out = ""
        if isinstance(exc.stdout, str):
            out += exc.stdout
        if isinstance(exc.stderr, str):
            out += exc.stderr
        return 124, out, True


def _read_csv(path: pathlib.Path) -> list[dict[str, str]]:
    if not path.exists():
        return []
    return list(csv.DictReader(io.StringIO(path.read_text(encoding="utf-8")), delimiter="\t"))


def _has_crash(code: int, out: str) -> bool:
    low = out.lower()
    return (
        code == 125
        or "unexpected error" in low
        or "assertion failed" in low
        or "z.overflow" in low
        or "invalid_argument" in low
        or "sizeof_error" in low
        or "sizeoferror" in low
        or "object_of_array_elem called on non-array" in low
        or "unexpected result: lval.from" in low
        or "fatal error" in low
    )


def _has_why3_error(out: str) -> bool:
    low = out.lower()
    return "why3 error" in low or "type mismatch" in low or "expects 3 arguments" in low or "[failure]" in low


def _is_valid_status(status: str) -> bool:
    s = status.strip().lower()
    return s in {"valid", "valid under hypotheses", "considered valid"}


def _run_wp_csv(
    cfile: pathlib.Path,
    extra_args: list[str],
    tmp: pathlib.Path,
    tag: str,
    timeout: int = 45,
) -> tuple[int, str, list[dict[str, str]], bool]:
    csv_out = tmp / f"{tag}.csv"
    cmd = ["frama-c", *WP_BASE_FLAGS, *extra_args, str(cfile), "-then", "-report-csv", str(csv_out)]
    code, out, to = _run(cmd, cwd=tmp, timeout=timeout)
    rows = _read_csv(csv_out)
    return code, out, rows, to


def _run_wp_session(
    tdir: pathlib.Path,
    cfile: str,
    session_dir: str,
    tmp: pathlib.Path,
    tag: str,
    extra_args: list[str] | None = None,
    timeout: int = 45,
) -> tuple[int, str, list[dict[str, str]], bool]:
    work = tmp / tag
    shutil.copytree(tdir, work)
    csv_out = work / "report.csv"
    cmd = [
        "frama-c",
        "-no-unicode",
        cfile,
        "-wp",
        "-wp-cache",
        "none",
        "-wp-prover",
        "script,alt-ergo",
        "-wp-session",
        session_dir,
        "-wp-timeout",
        "5",
        *(extra_args or []),
        "-then",
        "-report-csv",
        str(csv_out),
    ]
    code, out, to = _run(cmd, cwd=work, timeout=timeout)
    rows = _read_csv(csv_out)
    return code, out, rows, to


def _rows_for_file(rows: list[dict[str, str]], filename: str) -> list[dict[str, str]]:
    return [r for r in rows if (r.get("file") or "").endswith(filename)]


def _all_wp_goals_proved(out: str) -> bool:
    m = re.search(r"Proved goals:\s*(\d+)\s*/\s*(\d+)", out)
    if not m:
        return False
    proved, total = int(m.group(1)), int(m.group(2))
    return total > 0 and proved == total


def _is_implicit_exits_false(row: dict[str, str]) -> bool:
    return (row.get("property kind") or "").strip().lower() == "postcondition" and (
        row.get("property") or ""
    ).strip() == "\\false"


def _target_proved(
    rows: list[dict[str, str]],
    filename: str,
    kind_substr: str | None = None,
    prop_substr: str | None = None,
    stdout: str = "",
    allow_ensures_false: bool = False,
) -> bool:
    if kind_substr == "lemma":
        return _all_wp_goals_proved(stdout)
    matched = []
    for r in _rows_for_file(rows, filename):
        if (not allow_ensures_false) and _is_implicit_exits_false(r):
            continue
        k = (r.get("property kind") or "").lower()
        p = (r.get("property") or "").lower()
        if kind_substr and kind_substr.lower() not in k:
            continue
        if prop_substr and prop_substr.lower() not in p:
            continue
        matched.append(r)
    if not matched:
        return False
    if all(_is_valid_status(r.get("status", "")) for r in matched):
        return True
    # When all WP goals are proved (e.g. control with assigns/invariants marked
    # 'Partially proven' in -report-csv due to missing RTE guards), accept if
    # every WP goal succeeded and no target row is Unknown/Invalid/Failed.
    if stdout and _all_wp_goals_proved(stdout):
        return all((r.get("status") or "").strip().lower() not in {"unknown", "invalid", "failed"} for r in matched)
    return False


def _any_target_proved(
    rows: list[dict[str, str]],
    filename: str,
    kind_substr: str | None = None,
    prop_substr: str | None = None,
    stdout: str = "",
    allow_ensures_false: bool = False,
) -> bool:
    if kind_substr == "lemma":
        return _all_wp_goals_proved(stdout)
    for r in _rows_for_file(rows, filename):
        if (not allow_ensures_false) and _is_implicit_exits_false(r):
            continue
        k = (r.get("property kind") or "").lower()
        p = (r.get("property") or "").lower()
        if kind_substr and kind_substr.lower() not in k:
            continue
        if prop_substr and prop_substr.lower() not in p:
            continue
        if _is_valid_status(r.get("status", "")):
            return True
    return False


def _alias_sets_from_output(out: str) -> list[set[str]]:
    sets: list[set[str]] = []
    for m in re.finditer(r"\{([^{}]+)\}", out):
        items = {tok.strip() for tok in re.split(r"[;,]", m.group(1)) if tok.strip()}
        if len(items) >= 2:
            sets.append(items)
    return sets


def _are_aliased(out: str, a: str, b: str) -> bool:
    for s in _alias_sets_from_output(out):
        if a in s and b in s:
            return True
    return False


def _run_api_probe(rdir: pathlib.Path, tmp: pathlib.Path) -> dict[int, dict[str, Any]]:
    probe_ml = tmp / "wp_qed_api_probe.ml"
    shutil.copy2(rdir / "wp_qed_api_probe.ml", probe_ml)
    cmxs = tmp / "wp_qed_api_probe.cmxs"
    out_json = tmp / "wp_qed_api_probe.json"
    ocamlfind_cmd = ["ocamlfind"] if shutil.which("ocamlfind") is not None else ["opam", "exec", "--", "ocamlfind"]
    code, out, _ = _run(
        [
            *ocamlfind_cmd,
            "ocamlopt",
            "-shared",
            "-package",
            "zarith,qed,frama-c.kernel,frama-c-wp.core",
            "-o",
            str(cmxs),
            str(probe_ml),
        ],
        cwd=tmp,
        timeout=60,
    )
    if code != 0:
        raise RuntimeError(f"failed to compile wp_qed_api_probe.ml:\n{out}")
    env = dict(os.environ)
    env["WP_QED_PROBE_OUT"] = str(out_json)
    code, out, _ = _run(
        ["frama-c", "-no-unicode", "-load-module", str(cmxs)],
        cwd=tmp,
        timeout=45,
        env=env,
    )
    if code != 0 or not out_json.exists():
        raise RuntimeError(f"failed to run wp_qed_api_probe.cmxs (exit={code}):\n{out}")
    data = json.loads(out_json.read_text(encoding="utf-8"))
    return {int(e["issue"]): e for e in data["probes"]}


def cmd_replay(root: pathlib.Path, phase: str, out_path: pathlib.Path) -> int:
    if phase not in ("native", "patched"):
        print(f"invalid phase: {phase}", file=sys.stderr)
        return 2
    rdir = root / "dropin-integration" / "wp_full_v8_patch" / "reproducers"
    is_native = phase == "native"
    cases: list[dict[str, Any]] = []
    total_crashes = 0

    def add_case(
        issue: int,
        cid: str,
        core: str,
        subpatch: str,
        failure_class: str,
        defect_reproduced: bool,
        control_ok: bool,
        crash: bool,
        defect_detail: str,
        control_detail: str,
    ) -> None:
        nonlocal total_crashes
        if crash:
            total_crashes += 1
        defect_pass = defect_reproduced if is_native else ((not defect_reproduced) and (not crash))
        cases.append(
            {
                "issue": issue,
                "id": cid,
                "core": core,
                "subpatch": subpatch,
                "failure_class": failure_class,
                "phase": phase,
                "defect_reproduced": defect_reproduced,
                "defect_pass": defect_pass,
                "control_pass": control_ok,
                "crash": crash,
                "defect_detail": defect_detail,
                "control_detail": control_detail,
            }
        )

    with tempfile.TemporaryDirectory() as tmp_s:
        tmp = pathlib.Path(tmp_s)

        # ------------------------------------------------------------------
        # 1. WpQed_core: 6 internal OCaml API issues (#154-#156, #159, #163, #179)
        # ------------------------------------------------------------------
        api_results = _run_api_probe(rdir, tmp)
        for issue in (154, 155, 156, 159, 163, 179):
            e = api_results[issue]
            add_case(
                issue=issue,
                cid=e["id"],
                core="WpQed_core",
                subpatch="wp_qed_full",
                failure_class="soundness",
                defect_reproduced=bool(e["defect_reproduced"]),
                control_ok=bool(e["control_ok"]),
                crash=False,
                defect_detail=str(e["defect_detail"]),
                control_detail=str(e["control_detail"]),
            )

        # ------------------------------------------------------------------
        # 2. WpQed_core: 17 CLI issues (#157, #158, #160, #161, #166-#178)
        # ------------------------------------------------------------------
        qdir = rdir / "wp_qed"

        def run_wp_soundness(
            issue: int,
            cid: str,
            core: str,
            subpatch: str,
            repro_file: pathlib.Path,
            ctrl_file: pathlib.Path,
            extra_args: list[str],
            kind_substr: str | None = None,
            prop_substr: str | None = None,
            ctrl_kind: str | None = None,
            ctrl_prop: str | None = None,
            ctrl_extra: list[str] | None = None,
        ) -> None:
            rc, ro, rrows, rto = _run_wp_csv(repro_file, extra_args, tmp, f"d_{issue}")
            cc, co, crows, cto = _run_wp_csv(
                ctrl_file, extra_args if ctrl_extra is None else ctrl_extra, tmp, f"c_{issue}"
            )
            repro_proved = _any_target_proved(rrows, repro_file.name, kind_substr, prop_substr, stdout=ro)
            ctrl_proved = _target_proved(crows, ctrl_file.name, ctrl_kind, ctrl_prop, stdout=co)
            crash = _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto
            add_case(
                issue=issue,
                cid=cid,
                core=core,
                subpatch=subpatch,
                failure_class="soundness",
                defect_reproduced=repro_proved,
                control_ok=(cc == 0) and ctrl_proved and (not _has_crash(cc, co)),
                crash=crash,
                defect_detail=f"exit={rc} proved={repro_proved}",
                control_detail=f"exit={cc} proved={ctrl_proved}",
            )

        run_wp_soundness(
            157,
            "qed-157-pow-nonpos",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_157_pow_nonpos.c",
            qdir / "ctrl_157_pow_pos.c",
            ["-wp-prover", "qed"],
            kind_substr="lemma",
            ctrl_kind="lemma",
        )
        run_wp_soundness(
            158,
            "qed-158-lsl-cmp-nonzero",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_158_lsl_cmp_nonzero.c",
            qdir / "ctrl_158_lsl_cmp_pos.c",
            ["-wp-prover", "qed,alt-ergo"],
            kind_substr="lemma",
            ctrl_kind="lemma",
        )
        run_wp_soundness(
            160,
            "qed-160-lsl-cst-neg-shift",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_160_lsl_cst_neg_shift.c",
            qdir / "ctrl_160_lsl_cst_nonneg.c",
            ["-wp-prover", "qed,alt-ergo"],
            kind_substr="lemma",
            ctrl_kind="lemma",
        )

        # #161: Z.Overflow crash on large shift
        rc, ro, _, rto = _run_wp_csv(qdir / "repro_161_shift_overflow_crash.c", ["-wp-prover", "qed"], tmp, "d_161")
        cc, co, crows, cto = _run_wp_csv(qdir / "ctrl_161_shift_small.c", ["-wp-prover", "qed"], tmp, "c_161")
        repro_161 = rc != 0 or _has_crash(rc, ro)
        ctrl_161 = cc == 0 and _target_proved(crows, "ctrl_161_shift_small.c", "lemma", stdout=co)
        add_case(
            161,
            "qed-161-shift-overflow-crash",
            "WpQed_core",
            "wp_qed_full",
            "crash",
            defect_reproduced=repro_161,
            control_ok=ctrl_161,
            crash=(not is_native) and (repro_161 or rto or cto),
            defect_detail=f"exit={rc} crash={repro_161}",
            control_detail=f"exit={cc} proved={ctrl_161}",
        )

        run_wp_soundness(
            166,
            "qed-166-round-rtz-overflow",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_166_round_rtz_overflow.c",
            qdir / "ctrl_166_round_rne_overflow.c",
            ["-wp-prover", "qed,alt-ergo,z3"],
            kind_substr="lemma",
            ctrl_kind="lemma",
        )

        # #167: float bool if(x) Why3 TypeMismatch crash + -0.0f soundness
        rc, ro, rrows, rto = _run_wp_csv(
            qdir / "repro_167_float_bool_if.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "d_167"
        )
        cc, co, crows, cto = _run_wp_csv(
            qdir / "ctrl_167_float_bool_nonzero.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "c_167"
        )
        why3_167 = _has_why3_error(ro) or (not _target_proved(rrows, "repro_167_float_bool_if.c", "postcondition"))
        ctrl_167 = cc == 0 and _target_proved(crows, "ctrl_167_float_bool_nonzero.c", "postcondition")
        add_case(
            167,
            "qed-167-float-bool-if",
            "WpQed_core",
            "wp_qed_full",
            "crash",
            defect_reproduced=why3_167,
            control_ok=ctrl_167,
            crash=(not is_native) and (_has_crash(rc, ro) or _has_why3_error(ro) or rto or cto),
            defect_detail=f"exit={rc} why3_err={_has_why3_error(ro)} proved={_target_proved(rrows, 'repro_167_float_bool_if.c', 'postcondition')}",
            control_detail=f"exit={cc} proved={ctrl_167}",
        )

        run_wp_soundness(
            168,
            "qed-168-2d-array-reversal",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_168_2d_array_reversal.c",
            qdir / "ctrl_168_2d_array_exact.c",
            ["-wp-prover", "qed,alt-ergo"],
            kind_substr="assertion",
            ctrl_kind="postcondition",
        )
        # #169: ensures \false (use all-goals-proved check so implicit exits \false is not confused)
        rc, ro, rrows, rto = _run_wp_csv(
            qdir / "repro_169_array_oob_framed.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "d_169"
        )
        cc, co, crows, cto = _run_wp_csv(
            qdir / "ctrl_169_array_inbounds_framed.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "c_169"
        )
        repro_169 = _all_wp_goals_proved(ro)
        ctrl_169 = cc == 0 and _target_proved(crows, "ctrl_169_array_inbounds_framed.c", "postcondition", stdout=co)
        add_case(
            169,
            "qed-169-array-oob-framed",
            "WpQed_core",
            "wp_qed_full",
            "soundness",
            defect_reproduced=repro_169,
            control_ok=ctrl_169,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} all_proved={repro_169}",
            control_detail=f"exit={cc} proved={ctrl_169}",
        )

        # #170: u128/f32 chunk rank Why3 TypeMismatch
        rc, ro, rrows, rto = _run_wp_csv(
            qdir / "repro_170_chunk_rank_u128_f32.c",
            ["-machdep", "gcc_x86_64", "-wp-prover", "qed,alt-ergo,z3"],
            tmp,
            "d_170",
        )
        cc, co, crows, cto = _run_wp_csv(
            qdir / "ctrl_170_chunk_rank_u64_f32.c",
            ["-machdep", "gcc_x86_64", "-wp-prover", "qed,alt-ergo,z3"],
            tmp,
            "c_170",
        )
        why3_170 = _has_why3_error(ro) or (
            not _target_proved(rrows, "repro_170_chunk_rank_u128_f32.c", "postcondition")
        )
        ctrl_170 = cc == 0 and _target_proved(crows, "ctrl_170_chunk_rank_u64_f32.c", "postcondition")
        add_case(
            170,
            "qed-170-chunk-rank-u128-f32",
            "WpQed_core",
            "wp_qed_full",
            "soundness",
            defect_reproduced=why3_170,
            control_ok=ctrl_170,
            crash=(not is_native) and (_has_crash(rc, ro) or _has_why3_error(ro) or rto or cto),
            defect_detail=f"exit={rc} why3_err={_has_why3_error(ro)} proved={_target_proved(rrows, 'repro_170_chunk_rank_u128_f32.c', 'postcondition')}",
            control_detail=f"exit={cc} proved={ctrl_170}",
        )

        run_wp_soundness(
            171,
            "qed-171-addr-range-offset",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_171_addr_range_offset.c",
            qdir / "ctrl_171_addr_range_sep.c",
            ["-wp-prover", "qed,alt-ergo,z3"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )
        run_wp_soundness(
            172,
            "qed-172-memvar-2d-range",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_172_memvar_2d_range.c",
            qdir / "ctrl_172_memvar_2d_inbounds.c",
            ["-wp-prover", "qed"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )
        run_wp_soundness(
            173,
            "qed-173-memvar-loc-lt",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_173_memvar_loc_lt.c",
            qdir / "ctrl_173_memvar_loc_same.c",
            ["-wp-prover", "qed"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )
        # #174: Typed+ref ensures \false (use all-goals-proved check)
        rc, ro, rrows, rto = _run_wp_csv(
            qdir / "repro_174_cref_always_init.c",
            ["-wp-prover", "qed,alt-ergo", "-wp-model", "Typed+ref"],
            tmp,
            "d_174",
        )
        cc, co, crows, cto = _run_wp_csv(
            qdir / "ctrl_174_cref_init_written.c",
            ["-wp-prover", "qed,alt-ergo", "-wp-model", "Typed+ref"],
            tmp,
            "c_174",
        )
        repro_174 = _all_wp_goals_proved(ro)
        ctrl_174 = cc == 0 and _target_proved(crows, "ctrl_174_cref_init_written.c", "postcondition", stdout=co)
        add_case(
            174,
            "qed-174-cref-always-init",
            "WpQed_core",
            "wp_qed_full",
            "soundness",
            defect_reproduced=repro_174,
            control_ok=ctrl_174,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} all_proved={repro_174}",
            control_detail=f"exit={cc} proved={ctrl_174}",
        )
        run_wp_soundness(
            175,
            "qed-175-memtyped-obj-len",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_175_memtyped_obj_len.c",
            qdir / "ctrl_175_memtyped_obj_valid.c",
            ["-wp-prover", "qed,alt-ergo,z3"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )
        run_wp_soundness(
            176,
            "qed-176-const-local-valid",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_176_const_local_valid.c",
            qdir / "ctrl_176_const_local_valid_read.c",
            ["-wp-prover", "qed,alt-ergo,z3"],
            kind_substr="check",
            prop_substr="\\valid(&x)",
            ctrl_kind="check",
        )

        # #177: both tail-padding struct cast and ptr-to-ptr cast
        rc1, ro1, rrows1, rto1 = _run_wp_csv(
            qdir / "repro_177_layout_tail_pad.c", ["-wp-prover", "qed,alt-ergo"], tmp, "d_177a"
        )
        rc2, ro2, rrows2, rto2 = _run_wp_csv(
            qdir / "repro_177_layout_ptr_ptr.c", ["-wp-prover", "qed,alt-ergo"], tmp, "d_177b"
        )
        cc, co, crows, cto = _run_wp_csv(
            qdir / "ctrl_177_layout_first_member.c", ["-wp-prover", "qed,alt-ergo"], tmp, "c_177"
        )
        p177a = _any_target_proved(rrows1, "repro_177_layout_tail_pad.c", "postcondition")
        p177b = _any_target_proved(rrows2, "repro_177_layout_ptr_ptr.c", "postcondition")
        repro_177 = (p177a and p177b) if is_native else (p177a or p177b)
        ctrl_177 = cc == 0 and _target_proved(crows, "ctrl_177_layout_first_member.c", "postcondition")
        add_case(
            177,
            "qed-177-layout-fits-padding-ptr",
            "WpQed_core",
            "wp_qed_full",
            "soundness",
            defect_reproduced=repro_177,
            control_ok=ctrl_177,
            crash=_has_crash(rc1, ro1) or _has_crash(rc2, ro2) or _has_crash(cc, co) or rto1 or rto2 or cto,
            defect_detail=f"tail_pad={p177a} ptr_ptr={p177b}",
            control_detail=f"exit={cc} proved={ctrl_177}",
        )

        run_wp_soundness(
            178,
            "qed-178-typed-cast-pun",
            "WpQed_core",
            "wp_qed_full",
            qdir / "repro_178_typed_cast_pun.c",
            qdir / "ctrl_178_typed_cast_same.c",
            ["-wp-prover", "qed,alt-ergo", "-wp-model", "Typed+cast"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )

        # ------------------------------------------------------------------
        # 3. wp_vc_full.patch: 6 issues through WpVc_core (#219, #220, #227, #228, #230, #234)
        #    and #229 through upstream's own fix of TacOverflow.ml
        # ------------------------------------------------------------------
        vdir = rdir / "wp_vc"

        # #219: both loop assigns and asm assigns
        rc1, ro1, rrows1, rto1 = _run_wp_csv(
            vdir / "repro_219_guarded_assigns_loop.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "d_219a"
        )
        rc2, ro2, rrows2, rto2 = _run_wp_csv(
            vdir / "repro_219_guarded_assigns_asm.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "d_219b"
        )
        cc, co, crows, cto = _run_wp_csv(
            vdir / "ctrl_219_unguarded_assigns_loop.c", ["-wp-prover", "qed,alt-ergo,z3"], tmp, "c_219"
        )
        p219a = _any_target_proved(rrows1, "repro_219_guarded_assigns_loop.c", "assertion", stdout=ro1)
        p219b = _any_target_proved(
            rrows2, "repro_219_guarded_assigns_asm.c", "assertion", stdout=ro2
        ) or _all_wp_goals_proved(ro2)
        repro_219 = (p219a and p219b) if is_native else (p219a or p219b)
        ctrl_219 = cc == 0 and _target_proved(crows, "ctrl_219_unguarded_assigns_loop.c", "assertion", stdout=co)
        add_case(
            219,
            "vc-219-guarded-assigns-havoc",
            "WpVc_core",
            "wp_vc_full",
            "soundness",
            defect_reproduced=repro_219,
            control_ok=ctrl_219,
            crash=_has_crash(rc1, ro1) or _has_crash(rc2, ro2) or _has_crash(cc, co) or rto1 or rto2 or cto,
            defect_detail=f"loop_assert={p219a} asm_assert={p219b}",
            control_detail=f"exit={cc} proved={ctrl_219}",
        )

        # #220: indirect call dead exit
        run_wp_soundness(
            220,
            "vc-220-indirect-call-dead-exit",
            "WpVc_core",
            "wp_vc_full",
            vdir / "repro_220_indirect_call_dead_exit.c",
            vdir / "ctrl_220_no_call_dead_exit.c",
            ["-wp-prover", "qed,alt-ergo,z3"],
            kind_substr="postcondition",
            prop_substr="never",
            ctrl_kind="postcondition",
            ctrl_prop="never",
        )

        # #227: Wp.filter branch condition
        run_wp_soundness(
            227,
            "vc-227-filter-branch-condition",
            "WpVc_core",
            "wp_vc_full",
            vdir / "repro_227_filter_branch.c",
            vdir / "ctrl_227_filter_sound.c",
            ["-wp-fct", "f", "-wp-prover", "tip,alt-ergo", "-wp-script", "dry", "-wp-strategy", "Filt"],
            kind_substr="postcondition",
            ctrl_kind="postcondition",
        )

        # #228: recursive logic label permutation Why3 crash
        rc, ro, rrows, rto = _run_wp_csv(
            vdir / "repro_228_rec_logic_label_perm.c", ["-wp-prover", "alt-ergo,z3"], tmp, "d_228"
        )
        cc, co, crows, cto = _run_wp_csv(
            vdir / "ctrl_228_rec_logic_single_label.c", ["-wp-prover", "alt-ergo,z3"], tmp, "c_228"
        )
        repro_228 = _has_why3_error(ro) or (
            not _target_proved(rrows, "repro_228_rec_logic_label_perm.c", "postcondition")
        )
        ctrl_228 = cc == 0 and _target_proved(crows, "ctrl_228_rec_logic_single_label.c", "postcondition")
        add_case(
            228,
            "vc-228-rec-logic-label-perm",
            "WpVc_core",
            "wp_vc_full",
            "crash",
            defect_reproduced=repro_228,
            control_ok=ctrl_228,
            crash=(not is_native) and (_has_crash(rc, ro) or _has_why3_error(ro) or rto or cto),
            defect_detail=f"exit={rc} why3_err={_has_why3_error(ro)} proved={_target_proved(rrows, 'repro_228_rec_logic_label_perm.c', 'postcondition')}",
            control_detail=f"exit={cc} proved={ctrl_228}",
        )

        # #229: TacOverflow Lower. The patch replaces TacOverflow.ml by upstream's own fix
        # (upstream commit bc11f96c56); the patched file calls no extracted code.
        rc, ro, rrows, rto = _run_wp_session(vdir / "repro_229_tac_overflow_lower", "ovc.c", "s", tmp, "d_229")
        cc, co, crows, cto = _run_wp_session(vdir / "ctrl_229_tac_overflow_upper", "ov_hi.c", "s", tmp, "c_229")
        p229 = _any_target_proved(rrows, "ovc.c", "postcondition")
        c229 = cc == 0 and _target_proved(crows, "ov_hi.c", "postcondition")
        add_case(
            229,
            "vc-229-tac-overflow-lower",
            UPSTREAM_FIX,
            "wp_vc_full",
            "soundness",
            defect_reproduced=p229,
            control_ok=c229,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} proved={p229}",
            control_detail=f"exit={cc} proved={c229}",
        )

        # #230: TacCongruence div (IDIV_K + QDIV auto)
        rc1, ro1, rrows1, rto1 = _run_wp_session(
            vdir / "repro_230_tac_congruence_div", "l_dy.c", "r_l_dy", tmp, "d_230a"
        )
        rc2, ro2, rrows2, rto2 = _run_wp_session(
            vdir / "repro_230_tac_congruence_div", "l_dd.c", "r_l_dd", tmp, "d_230b"
        )
        rc3, ro3, rrows3, rto3 = _run_wp_csv(
            vdir / "repro_230_tac_congruence_div" / "l_q1.c",
            ["-wp-auto", "wp:congruence", "-wp-prover", "alt-ergo"],
            tmp,
            "d_230c",
        )
        cc, co, crows, cto = _run_wp_csv(
            vdir / "ctrl_230_tac_congruence_sound.c",
            ["-wp-auto", "wp:congruence", "-wp-prover", "alt-ergo"],
            tmp,
            "c_230",
        )
        p230a = _any_target_proved(rrows1, "l_dy.c", "lemma", stdout=ro1)
        p230b = _any_target_proved(rrows2, "l_dd.c", "lemma", stdout=ro2)
        p230c = _any_target_proved(rrows3, "l_q1.c", "lemma", stdout=ro3)
        repro_230 = (p230a and p230b and p230c) if is_native else (p230a or p230b or p230c)
        c230 = cc == 0 and _target_proved(crows, "ctrl_230_tac_congruence_sound.c", "lemma", stdout=co)
        add_case(
            230,
            "vc-230-tac-congruence-div",
            "WpVc_core",
            "wp_vc_full",
            "soundness",
            defect_reproduced=repro_230,
            control_ok=c230,
            crash=(
                _has_crash(rc1, ro1)
                or _has_crash(rc2, ro2)
                or _has_crash(rc3, ro3)
                or _has_crash(cc, co)
                or rto1
                or rto2
                or rto3
                or cto
            ),
            defect_detail=f"l_dy={p230a} l_dd={p230b} l_q1={p230c}",
            control_detail=f"exit={cc} proved={c230}",
        )

        # #234: TacHavoc Wp.separated empty range
        rc, ro, rrows, rto = _run_wp_session(vdir / "repro_234_tac_separated_empty", "sep1.c", "s", tmp, "d_234")
        cc, co, crows, cto = _run_wp_session(vdir / "ctrl_234_tac_separated_nonempty", "sep_ok.c", "s", tmp, "c_234")
        p234 = _any_target_proved(rrows, "sep1.c", "lemma", stdout=ro)
        c234 = cc == 0 and _target_proved(crows, "sep_ok.c", "lemma", stdout=co)
        add_case(
            234,
            "vc-234-tac-separated-empty",
            "WpVc_core",
            "wp_vc_full",
            "soundness",
            defect_reproduced=p234,
            control_ok=c234,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} proved={p234}",
            control_detail=f"exit={cc} proved={c234}",
        )

        # ------------------------------------------------------------------
        # 4. WpRegionWhy3_core: Region/MemVal/ZeroAlias (#283-#291)
        # ------------------------------------------------------------------
        gdir = rdir / "wp_region"
        reg_args = ["-wp-prover", "qed,alt-ergo,z3", "-wp-model", "region"]

        run_wp_soundness(
            283,
            "reg-283-field-included",
            "WpRegionWhy3_core",
            "wp_region_memval",
            gdir / "repro_283_region_field_addr.c",
            gdir / "ctrl_283_region_disjoint_fields.c",
            reg_args,
            kind_substr="assertion",
            ctrl_kind="assertion",
        )
        run_wp_soundness(
            284,
            "reg-284-formals-separated",
            "WpRegionWhy3_core",
            "wp_region_memval",
            gdir / "repro_284_region_formals.c",
            gdir / "ctrl_284_region_formals_sep.c",
            reg_args,
            kind_substr="assertion",
            ctrl_kind="assertion",
        )
        run_wp_soundness(
            285,
            "reg-285-global-init",
            "WpRegionWhy3_core",
            "wp_region_memval",
            gdir / "repro_285_region_global_init.c",
            gdir / "ctrl_285_region_global_disjoint.c",
            reg_args,
            kind_substr="assertion",
            ctrl_kind="assertion",
        )
        run_wp_soundness(
            286,
            "reg-286-uintptr-roundtrip",
            "WpRegionWhy3_core",
            "wp_region_memval",
            gdir / "repro_286_region_uintptr.c",
            gdir / "ctrl_286_region_uintptr_disjoint.c",
            reg_args,
            kind_substr="assertion",
            ctrl_kind="assertion",
        )

        # #287: both bytecopy and contractcopy
        rc1, ro1, rrows1, rto1 = _run_wp_csv(gdir / "repro_287_region_bytecopy.c", reg_args, tmp, "d_287a")
        rc2, ro2, rrows2, rto2 = _run_wp_csv(
            gdir / "repro_287_region_contractcopy.c", [*reg_args, "-wp-fct", "main"], tmp, "d_287b"
        )
        cc, co, crows, cto = _run_wp_csv(gdir / "ctrl_287_region_bytecopy_disjoint.c", reg_args, tmp, "c_287")
        p287a = _any_target_proved(rrows1, "repro_287_region_bytecopy.c", "assertion")
        p287b = _any_target_proved(rrows2, "repro_287_region_contractcopy.c", "assertion")
        repro_287 = (p287a and p287b) if is_native else (p287a or p287b)
        c287 = cc == 0 and _target_proved(crows, "ctrl_287_region_bytecopy_disjoint.c", "assertion")
        add_case(
            287,
            "reg-287-bytecopy-pointer",
            "WpRegionWhy3_core",
            "wp_region_memval",
            "soundness",
            defect_reproduced=repro_287,
            control_ok=c287,
            crash=_has_crash(rc1, ro1) or _has_crash(rc2, ro2) or _has_crash(cc, co) or rto1 or rto2 or cto,
            defect_detail=f"bytecopy={p287a} contractcopy={p287b}",
            control_detail=f"exit={cc} proved={c287}",
        )

        run_wp_soundness(
            288,
            "reg-288-from-nothing",
            "WpRegionWhy3_core",
            "wp_region_memval",
            gdir / "repro_288_region_from_nothing.c",
            gdir / "ctrl_288_region_from_nothing_disjoint.c",
            reg_args,
            kind_substr="assertion",
            ctrl_kind="assertion",
        )

        # #289: MemVal (-eva -then -wp -wp-model eva) — all 3 live reproducers
        def run_eva_wp(cfile: pathlib.Path, tag: str) -> tuple[int, str, list[dict[str, str]], bool]:
            csv_out = tmp / f"{tag}.csv"
            cmd = [
                "frama-c",
                "-no-unicode",
                str(cfile),
                "-eva",
                "-then",
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo,z3",
                "-wp-timeout",
                "10",
                "-wp-model",
                "eva",
                "-then",
                "-report-csv",
                str(csv_out),
            ]
            code, out, to = _run(cmd, cwd=tmp, timeout=45)
            return code, out, _read_csv(csv_out), to

        rc1, ro1, rrows1, rto1 = run_eva_wp(gdir / "repro_289_eva_separated.c", "d_289a")
        rc2, ro2, rrows2, rto2 = run_eva_wp(gdir / "repro_289_eva_initialized.c", "d_289c")
        rc3, ro3, rrows3, rto3 = run_eva_wp(gdir / "repro_289_eva_valid_read.c", "d_289d")
        cc, co, crows, cto = run_eva_wp(gdir / "ctrl_289_eva_sound.c", "c_289")
        p289a = _any_target_proved(rrows1, "repro_289_eva_separated.c", "assertion")
        p289c = _any_target_proved(rrows2, "repro_289_eva_initialized.c", "assertion")
        p289d = _any_target_proved(rrows3, "repro_289_eva_valid_read.c", "assertion")
        repro_289 = (p289a and p289c and p289d) if is_native else (p289a or p289c or p289d)
        c289 = cc == 0 and _target_proved(crows, "ctrl_289_eva_sound.c", "assertion")
        add_case(
            289,
            "reg-289-memval-may-must",
            "WpRegionWhy3_core",
            "wp_region_memval",
            "soundness",
            defect_reproduced=repro_289,
            control_ok=c289,
            crash=(
                _has_crash(rc1, ro1)
                or _has_crash(rc2, ro2)
                or _has_crash(rc3, ro3)
                or _has_crash(cc, co)
                or rto1
                or rto2
                or rto3
                or cto
            ),
            defect_detail=f"sep={p289a} init={p289c} valid_read={p289d}",
            control_detail=f"exit={cc} proved={c289}",
        )

        # #290: Region 3 crashes (absaddr, fam, incomplete_array)
        rc1, ro1, rto1 = _run(
            ["frama-c", "-no-unicode", str(gdir / "repro_290_region_absaddr_crash.c"), "-region"],
            cwd=tmp,
            timeout=30,
        )
        rc2, ro2, _, rto2 = _run_wp_csv(gdir / "repro_290_region_fam_crash.c", reg_args, tmp, "d_290b")
        rc3, ro3, _, rto3 = _run_wp_csv(gdir / "repro_290_region_incomplete_array_crash.c", reg_args, tmp, "d_290c")
        cc, co, _, cto = _run_wp_csv(gdir / "ctrl_290_region_normal_struct.c", reg_args, tmp, "c_290")
        c290a = rc1 != 0 or _has_crash(rc1, ro1)
        c290b = rc2 != 0 or _has_crash(rc2, ro2)
        c290c = rc3 != 0 or _has_crash(rc3, ro3)
        repro_290 = (c290a and c290b and c290c) if is_native else (c290a or c290b or c290c)
        ctrl_290 = cc == 0 and (not _has_crash(cc, co))
        add_case(
            290,
            "reg-290-region-crashes",
            "WpRegionWhy3_core",
            "wp_region_memval",
            "crash",
            defect_reproduced=repro_290,
            control_ok=ctrl_290,
            crash=(not is_native) and (repro_290 or rto1 or rto2 or rto3 or cto),
            defect_detail=f"absaddr={c290a} fam={c290b} incomplete={c290c}",
            control_detail=f"exit={cc}",
        )

        # #291: ZeroAlias p[0] crash
        za_args = ["-wp-prover", "qed,alt-ergo", "-wp-model", "zeroalias"]
        rc, ro, _, rto = _run_wp_csv(gdir / "repro_291_zeroalias_array_crash.c", za_args, tmp, "d_291")
        cc, co, _, cto = _run_wp_csv(gdir / "ctrl_291_zeroalias_fixed_array.c", za_args, tmp, "c_291")
        repro_291 = rc != 0 or _has_crash(rc, ro)
        ctrl_291 = cc == 0 and (not _has_crash(cc, co))
        add_case(
            291,
            "reg-291-zeroalias-array-crash",
            "WpRegionWhy3_core",
            "wp_region_memval",
            "crash",
            defect_reproduced=repro_291,
            control_ok=ctrl_291,
            crash=(not is_native) and (repro_291 or rto or cto),
            defect_detail=f"exit={rc} crash={repro_291}",
            control_detail=f"exit={cc}",
        )

        # ------------------------------------------------------------------
        # 5. WpRegionWhy3_core: Alias (#292-#297)
        # ------------------------------------------------------------------
        adir = rdir / "alias"

        def run_alias(cfile: pathlib.Path) -> tuple[int, str, bool]:
            return _run(
                ["frama-c", "-no-unicode", str(cfile), "-alias", "-alias-verbose", "3", "-no-variadic-translation"],
                cwd=tmp,
                timeout=30,
            )

        # #292: 4 Alias crashes (a1, a1b, a2, a4)
        a_res = [
            run_alias(adir / name)
            for name in (
                "repro_292_alias_a1.c",
                "repro_292_alias_a1b.c",
                "repro_292_alias_a2.c",
                "repro_292_alias_a4.c",
            )
        ]
        cc, co, cto = run_alias(adir / "ctrl_292_alias_direct_call.c")
        a_crashes = [code != 0 or _has_crash(code, out) for code, out, _ in a_res]
        repro_292 = all(a_crashes) if is_native else any(a_crashes)
        ctrl_292 = cc == 0 and (not _has_crash(cc, co))
        add_case(
            292,
            "alias-292-crashes",
            "WpRegionWhy3_core",
            "alias_full",
            "crash",
            defect_reproduced=repro_292,
            control_ok=ctrl_292,
            crash=(not is_native) and (repro_292 or any(to for _, _, to in a_res) or cto),
            defect_detail=f"a1={a_crashes[0]} a1b={a_crashes[1]} a2={a_crashes[2]} a4={a_crashes[3]}",
            control_detail=f"exit={cc}",
        )

        # #293: struct copy + struct init
        rc1, ro1, rto1 = run_alias(adir / "repro_293_alias_struct_copy.c")
        rc2, ro2, rto2 = run_alias(adir / "repro_293_alias_struct_init.c")
        cc, co, cto = run_alias(adir / "ctrl_293_alias_disjoint_structs.c")
        m293a = not _are_aliased(ro1, "s1.f", "r")
        m293b = not _are_aliased(ro2, "s1.f", "r")
        repro_293 = (m293a and m293b) if is_native else (m293a or m293b)
        ctrl_293 = cc == 0 and _are_aliased(co, "s2.f", "r") and (not _are_aliased(co, "s1.f", "r"))
        add_case(
            293,
            "alias-293-struct-copy",
            "WpRegionWhy3_core",
            "alias_full",
            "soundness",
            defect_reproduced=repro_293,
            control_ok=ctrl_293,
            crash=_has_crash(rc1, ro1) or _has_crash(rc2, ro2) or _has_crash(cc, co) or rto1 or rto2 or cto,
            defect_detail=f"copy_missing={m293a} init_missing={m293b}",
            control_detail=f"exit={cc} disjoint_ok={ctrl_293}",
        )

        # #294: union fields
        rc, ro, rto = run_alias(adir / "repro_294_alias_union_fields.c")
        cc, co, cto = run_alias(adir / "ctrl_294_alias_disjoint_struct_fields.c")
        m294 = not _are_aliased(ro, "u.p", "r")
        ctrl_294 = cc == 0 and _are_aliased(co, "u.q", "r") and (not _are_aliased(co, "u.p", "r"))
        add_case(
            294,
            "alias-294-union-fields",
            "WpRegionWhy3_core",
            "alias_full",
            "soundness",
            defect_reproduced=m294,
            control_ok=ctrl_294,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"union_alias_missing={m294}",
            control_detail=f"exit={cc} disjoint_ok={ctrl_294}",
        )

        # #295: global summary instantiation
        rc, ro, rto = run_alias(adir / "repro_295_alias_global_summary.c")
        cc, co, cto = run_alias(adir / "ctrl_295_alias_two_globals.c")
        m295 = not (_are_aliased(ro, "p", "q") or _are_aliased(ro, "*p", "*q"))
        ctrl_295 = cc == 0 and (not _are_aliased(co, "p", "q")) and (not _are_aliased(co, "*p", "*q"))
        add_case(
            295,
            "alias-295-global-summary",
            "WpRegionWhy3_core",
            "alias_full",
            "soundness",
            defect_reproduced=m295,
            control_ok=ctrl_295,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"global_alias_missing={m295}",
            control_detail=f"exit={cc} disjoint_ok={ctrl_295}",
        )

        # #296: depth-2 loop fixpoint
        rc, ro, rto = run_alias(adir / "repro_296_alias_loop_fixpoint.c")
        cc, co, cto = run_alias(adir / "ctrl_296_alias_no_loop_alias.c")
        m296 = not _are_aliased(ro, "pa", "pb")
        ctrl_296 = cc == 0 and (not _are_aliased(co, "pa", "pb"))
        add_case(
            296,
            "alias-296-loop-fixpoint",
            "WpRegionWhy3_core",
            "alias_full",
            "soundness",
            defect_reproduced=m296,
            control_ok=ctrl_296,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"loop_alias_missing={m296}",
            control_detail=f"exit={cc} disjoint_ok={ctrl_296}",
        )

        # #297: struct & first-member cast
        rc, ro, rto = run_alias(adir / "repro_297_alias_first_member_cast.c")
        cc, co, cto = run_alias(adir / "ctrl_297_alias_second_member.c")
        m297 = not (_are_aliased(ro, "pi->g", "r") or _are_aliased(ro, "(*pi).g", "r"))
        ctrl_297 = cc == 0 and (not _are_aliased(co, "o.in.g", "r"))
        add_case(
            297,
            "alias-297-first-member-cast",
            "WpRegionWhy3_core",
            "alias_full",
            "soundness",
            defect_reproduced=m297,
            control_ok=ctrl_297,
            crash=_has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"cast_alias_missing={m297}",
            control_detail=f"exit={cc} disjoint_ok={ctrl_297}",
        )

    defect_pass = sum(1 for c in cases if c["defect_pass"])
    control_pass = sum(1 for c in cases if c["control_pass"])
    all_passed = (
        len(cases) == 45
        and defect_pass == len(cases)
        and control_pass == len(cases)
        and (is_native or total_crashes == 0)
    )
    summary = {
        "phase": phase,
        "total_cases": len(cases),
        "defect_pass": defect_pass,
        "control_pass": control_pass,
        "crashes": total_crashes,
        "all_passed": all_passed,
        "cases": cases,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    for c in cases:
        if not c["defect_pass"] or not c["control_pass"]:
            print(
                f"[{phase}] FAIL #{c['issue']} {c['id']}: "
                f"defect_pass={c['defect_pass']} ({c['defect_detail']}) "
                f"ctrl_pass={c['control_pass']} ({c['control_detail']})",
                file=sys.stderr,
            )
    print(
        f"[{phase}] total={len(cases)} defect_pass={defect_pass}/{len(cases)} "
        f"control_pass={control_pass}/{len(cases)} crashes={total_crashes}"
    )
    return 0 if all_passed else 1


def _extract_results_tar(tgz: pathlib.Path) -> dict[str, bytes]:
    out: dict[str, bytes] = {}
    if not tgz.exists():
        return out
    with tarfile.open(tgz, "r:gz") as tf:
        for m in tf.getmembers():
            if m.isfile():
                f = tf.extractfile(m)
                if f is not None:
                    out[m.name] = f.read()
    return out


def compare_ptests(
    native_tgz: pathlib.Path,
    patched_tgz: pathlib.Path,
    cls_path: pathlib.Path,
) -> dict[str, Any]:
    nat = _extract_results_tar(native_tgz)
    pat = _extract_results_tar(patched_tgz)
    sys.path.insert(0, str(cls_path.resolve().parents[1]))
    import ptests_allowlist  # the allowlist of this layer's stack, read from the generated classification files

    allow = ptests_allowlist.allowlist(cls_path.parent.name, cls_path.resolve().parents[1])
    s_fixes_cfg: dict[str, str] = {k: v["reason"] for k, v in allow.items() if v["category"] == "soundness_fix"}
    p_diffs_cfg: dict[str, str] = {k: v["reason"] for k, v in allow.items() if v["category"] == "precision"}

    def test_key(member: str) -> str:
        m = member.lstrip("./")
        if m.startswith("_build/default/"):
            m = m[len("_build/default/") :]
        parts = m.split("/")
        cleaned = [p for p in parts if not p.startswith("result")]
        s = "/".join(cleaned)
        for suf in (".res.log", ".err.log"):
            if s.endswith(suf):
                return s[: -len(suf)]
        return s

    by_case: dict[str, list[str]] = {}
    for m in sorted(set(nat) | set(pat)):
        if not (m.endswith(".res.log") or m.endswith(".err.log")):
            continue
        by_case.setdefault(test_key(m), []).append(m)

    identical = 0
    soundness_fixes: list[dict[str, str]] = []
    precision_diffs: list[dict[str, str]] = []
    unexpected: list[str] = []
    by_suite: dict[str, dict[str, int]] = {}

    for k, members in sorted(by_case.items()):
        segs = k.split("/")
        suite = "/".join(segs[:4]) if len(segs) >= 4 else k
        st = by_suite.setdefault(
            suite, {"total": 0, "identical": 0, "soundness_fix": 0, "precision": 0, "unexpected": 0}
        )
        st["total"] += 1
        if all(nat.get(m) == pat.get(m) for m in members):
            identical += 1
            st["identical"] += 1
        elif k in s_fixes_cfg:
            soundness_fixes.append({"test": k, "reason": s_fixes_cfg[k]})
            st["soundness_fix"] += 1
        elif k in p_diffs_cfg:
            precision_diffs.append({"test": k, "reason": p_diffs_cfg[k]})
            st["precision"] += 1
        else:
            unexpected.append(k)
            st["unexpected"] += 1

    return {
        "total": len(by_case),
        "identical": identical,
        "differing": len(by_case) - identical,
        "soundness_fixes": soundness_fixes,
        "precision_diffs": precision_diffs,
        "unexpected": unexpected,
        "by_suite": by_suite,
    }


def cmd_report(root: pathlib.Path, out_dir: pathlib.Path, out_json: pathlib.Path) -> int:
    comp = json.loads((out_dir / "composition_check.json").read_text(encoding="utf-8"))
    nat_replay = json.loads((out_dir / "native/wp_v8_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/wp_v8_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/wp_full_v8_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    non_eva_path = out_dir / "patched/non_eva_wp_replay.json"
    non_eva_wp_summary = None
    non_eva_ok = True
    if non_eva_path.exists():
        ne_data = json.loads(non_eva_path.read_text(encoding="utf-8"))
        wp_cases = [
            c
            for c in ne_data.get("cases", [])
            if c.get("subsystem") in ("wp", "wp_qed", "wp_vc", "wp_region", "wp_region_why3")
        ]
        bad_ne = [c for c in wp_cases if not c.get("sound", False) or c.get("crash", False)]
        non_eva_ok = len(wp_cases) > 0 and len(bad_ne) == 0
        non_eva_wp_summary = {
            "total": len(wp_cases),
            "passed": len(wp_cases) - len(bad_ne),
            "failures": [c["id"] for c in bad_ne],
            "all_passed": non_eva_ok,
        }

    v4_path = out_dir / "patched/v4_wpbackend_replay.json"
    v4_wp_summary = None
    v4_ok = True
    if v4_path.exists():
        v4_data = json.loads(v4_path.read_text(encoding="utf-8"))
        wb_cases = [
            c
            for c in v4_data.get("cases", [])
            if c.get("core") == "WpBackend_core" or c.get("subsystem") == "wpbackend"
        ]
        bad_v4 = [c for c in wb_cases if not c.get("sound", c.get("passed", False)) or c.get("crash", False)]
        v4_ok = len(wb_cases) > 0 and len(bad_v4) == 0
        v4_wp_summary = {
            "total": len(wb_cases),
            "passed": len(wb_cases) - len(bad_v4),
            "failures": [c.get("id", str(c.get("issue", ""))) for c in bad_v4],
            "all_passed": v4_ok,
        }

    per_core: dict[str, dict[str, int]] = {}
    for c in pat_replay["cases"]:
        d = per_core.setdefault(c["core"], {"total": 0, "fixed": 0, "controls_ok": 0})
        d["total"] += 1
        if c["defect_pass"]:
            d["fixed"] += 1
        if c["control_pass"]:
            d["controls_ok"] += 1

    overall_passed = (
        comp["passed"]
        and nat_replay["all_passed"]
        and pat_replay["all_passed"]
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and non_eva_ok
        and v4_ok
    )

    by_upstream = sorted(c["issue"] for c in pat_replay["cases"] if c["core"] == UPSTREAM_FIX)
    report = {
        "passed": overall_passed,
        "core_count": 46,
        "v8a_defects_wired": len(pat_replay["cases"]) - len(by_upstream),
        "issues_fixed_by_upstream_code": by_upstream,
        "build_seconds": build_seconds,
        "composition": comp,
        "per_core": per_core,
        "native_replay": {
            "total_cases": nat_replay["total_cases"],
            "reproduced": nat_replay["defect_pass"],
            "controls_passed": nat_replay["control_pass"],
            "all_passed": nat_replay["all_passed"],
        },
        "patched_replay": {
            "total_cases": pat_replay["total_cases"],
            "fixed": pat_replay["defect_pass"],
            "controls_passed": pat_replay["control_pass"],
            "crashes": pat_replay["crashes"],
            "all_passed": pat_replay["all_passed"],
        },
        "non_eva_wp_nonregression": non_eva_wp_summary,
        "v4_wpbackend_nonregression": v4_wp_summary,
        "ptests": ptests,
        "cases": pat_replay["cases"],
    }
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(
        f"[report] passed={overall_passed} "
        f"native_repro={nat_replay['defect_pass']}/{nat_replay['total_cases']} "
        f"patched_fixed={pat_replay['defect_pass']}/{pat_replay['total_cases']} "
        f"controls={pat_replay['control_pass']}/{pat_replay['total_cases']} "
        f"ptests={ptests['identical']}/{ptests['total']} identical "
        f"(soundness={len(ptests['soundness_fixes'])}, prec={len(ptests['precision_diffs'])}, "
        f"unexpected={len(ptests['unexpected'])}) "
        f"non_eva_wp={non_eva_wp_summary} v4_wpbackend={v4_wp_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: wp_full_v8_report.py <check-composition|replay|report> ...", file=sys.stderr)
        return 2
    cmd = sys.argv[1]
    if cmd == "check-composition":
        return cmd_check_composition(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]))
    if cmd == "replay":
        return cmd_replay(pathlib.Path(sys.argv[2]), sys.argv[3], pathlib.Path(sys.argv[4]))
    if cmd == "report":
        return cmd_report(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]), pathlib.Path(sys.argv[4]))
    print(f"unknown command: {cmd}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
