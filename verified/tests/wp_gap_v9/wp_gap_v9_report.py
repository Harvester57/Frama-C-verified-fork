#!/usr/bin/env python3
"""Offline validation, replay, ptests comparison, and report generator for
dropin-integration/wp_gap_v9_patch/ (Drop-In v9a: wiring WpGap_core Stage 49
live defects #422-#429 and #288 Typed root cause additively on top of the
11-layer 46-core Frama-C 35.0~~dev stack).
"""

from __future__ import annotations

import json
import pathlib
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from typing import Any

WP_GAP_V9_SUBPATCHES = [
    "wp_gap_dune",
    "wp_gap_memory",
    "wp_gap_logic",
    "wp_gap_import_driver",
]

ALLOWED_PREFIXES = (
    "plugins/wp/",
    "plugins/region/",
    "src/lib/qed/",
)

FORBIDDEN_PREFIXES = (
    "src/lib/dune",
    "src/lib/arithmetic/",
    "src/kernel/",
    "plugins/eva/",
)

# Preceding WP layers that wp_gap_v9_patch explicitly composes on top of additively.
ALLOWED_ADDITIVE_OVERLAPS: dict[str, set[str]] = {
    "non_eva_patch": {"plugins/wp/src/dune"},
    "v4_patch": {"plugins/wp/src/dune"},
    "wp_full_v8_patch": {
        "plugins/wp/src/Factory.ml",
        "plugins/wp/src/MemVar.ml",
    },
}

EXPECTED_ISSUES = [288, 422, 423, 424, 425, 426, 427, 428, 429]

WP5 = ["-no-unicode", "-wp", "-wp-prover", "qed,alt-ergo", "-wp-timeout", "5", "-wp-cache", "none", "-wp-par", "2"]
WP5Z = ["-no-unicode", "-wp", "-wp-prover", "qed,alt-ergo,z3", "-wp-timeout", "5", "-wp-cache", "none", "-wp-par", "2"]
WP10 = [
    "-no-unicode",
    "-wp",
    "-wp-prover",
    "qed,alt-ergo,z3,cvc5",
    "-wp-timeout",
    "10",
    "-wp-cache",
    "none",
    "-wp-par",
    "2",
]


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    v9_dir = root / "dropin-integration" / "wp_gap_v9_patch"
    patches_dir = v9_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_v9: set[str] = set()
    errors: list[str] = []

    for sub in WP_GAP_V9_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        fs = patch_touched_files(p)
        if not fs:
            errors.append(f"empty patch: {p}")
        overlap = all_v9 & fs
        if overlap:
            errors.append(f"overlap between wp_gap_v9 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if not f.startswith(ALLOWED_PREFIXES):
                errors.append(f"sub-patch {sub} touches file outside allowed WP/Region/Qed roots: {f}")
            if any(f == fp or f.startswith(fp) for fp in FORBIDDEN_PREFIXES):
                errors.append(f"sub-patch {sub} touches forbidden root: {f}")
        # Hygiene: reject constant probes / ignore of Rocq calls in added lines
        added_lines = [
            ln[1:]
            for ln in p.read_text(encoding="utf-8").splitlines()
            if ln.startswith("+") and not ln.startswith("+++")
        ]
        added_text = "\n".join(added_lines)
        if "api_refusage_288_is_heap" in added_text:
            errors.append(f"sub-patch {sub} uses constant probe api_refusage_288_is_heap")
        if re.search(r"ignore\s*\(?[^\n]*Wp_gap_core_rocq", added_text):
            errors.append(f"sub-patch {sub} ignores Wp_gap_core_rocq result")
        all_v9 |= fs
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
        "wp_full_v8_patch": sorted((root / "dropin-integration/wp_full_v8_patch/patches").glob("*.patch")),
        "cil_acsl_full_v8_patch": sorted((root / "dropin-integration/cil_acsl_full_v8_patch/patches").glob("*.patch")),
    }
    overlaps: dict[str, list[str]] = {}
    for layer, paths in other_layers.items():
        layer_files: set[str] = set()
        for lp in paths:
            if lp.exists():
                layer_files |= patch_touched_files(lp)
        ov = sorted(all_v9 & layer_files)
        allowed = ALLOWED_ADDITIVE_OVERLAPS.get(layer, set())
        unexpected = sorted(set(ov) - allowed)
        if unexpected:
            errors.append(f"unexpected overlap with {layer}: {unexpected}")
        overlaps[layer] = ov

    # Verify extracted core hygiene (read-only stage file)
    ext_ml = root / "wp-gap-verified/rocq/extracted/wp_gap_core_rocq.ml"
    if not ext_ml.exists():
        errors.append(f"missing extracted core: {ext_ml}")
    else:
        ext_txt = ext_ml.read_text(encoding="utf-8")
        for tok in ("Obj.magic", "assert false", " == ", " ref "):
            if tok in ext_txt:
                errors.append(f"extracted core hygiene failure ({tok.strip()}) in {ext_ml}")

    # Verify no vendored .ml/.mli extracted files inside wp_gap_v9_patch/
    vendored = [
        str(p.relative_to(v9_dir))
        for p in v9_dir.rglob("*")
        if p.is_file() and p.name.endswith(("_rocq.ml", "_rocq.mli", "zarith_shim.ml"))
    ]
    if vendored:
        errors.append(f"vendored extracted files forbidden in wp_gap_v9_patch: {vendored}")

    result = {
        "passed": len(errors) == 0,
        "subpatch_count": len(WP_GAP_V9_SUBPATCHES),
        "total_patched_files": len(all_v9),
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


def _run(cmd: list[str], cwd: pathlib.Path, timeout: int = 60) -> tuple[int, str, bool]:
    try:
        proc = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout)
        return proc.returncode, proc.stdout + proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        out = ""
        if isinstance(exc.stdout, str):
            out += exc.stdout
        if isinstance(exc.stderr, str):
            out += exc.stderr
        return 124, out, True


def _has_crash(code: int, out: str) -> bool:
    low = out.lower()
    return (
        code == 125
        or "unexpected error" in low
        or "assertion failed" in low
        or "z.overflow" in low
        or "invalid_argument" in low
        or "fatal error" in low
    )


def _prop_status(out: str, prop_substr: str) -> str | None:
    for line in out.splitlines():
        if prop_substr in line:
            m = re.match(r"^\s*\[([^\]]+)\]\s*", line)
            if m:
                return m.group(1).strip()
    return None


def _is_valid(status: str | None) -> bool:
    if status is None:
        return False
    return status.strip().lower() in {"valid", "valid under hypotheses", "considered valid"}


def cmd_replay(root: pathlib.Path, phase: str, out_path: pathlib.Path) -> int:
    if phase not in ("native", "patched"):
        print(f"invalid phase: {phase}", file=sys.stderr)
        return 2
    rdir = root / "dropin-integration" / "wp_gap_v9_patch" / "reproducers"
    is_native = phase == "native"
    cases: list[dict[str, Any]] = []
    total_crashes = 0

    def add_case(
        issue: int,
        cid: str,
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
                "core": "WpGap_core",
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
        work = pathlib.Path(tmp_s) / "live"
        shutil.copytree(rdir, work)
        tac_dir = work / "tactics" / "tac_bitrange"

        # 1. #422: MemoryContext.main_separation with nullable_args
        rc, ro, rto = _run(
            [
                "frama-c",
                *WP5Z,
                "-wp-model",
                "Caveat",
                "-wp-no-rte",
                "-wp-check-memory-model",
                "bug_caveat_nullable.c",
                "-then",
                "-report",
            ],
            cwd=work,
        )
        cc, co, cto = _run(
            [
                "frama-c",
                *WP5Z,
                "-wp-model",
                "Caveat",
                "-wp-no-rte",
                "-wp-check-memory-model",
                "ctl_caveat_nullable.c",
                "-then",
                "-report",
            ],
            cwd=work,
        )
        st_422 = _prop_status(ro, "Post-condition 'A'")
        has_unknown_422 = ("Unknown" in ro) and ("To be validated" in ro)
        repro_422 = _is_valid(st_422) and (not has_unknown_422)
        ctrl_422 = cc == 0 and ("Unknown" in co) and ("To be validated" in co) and (not _has_crash(cc, co))
        add_case(
            422,
            "bug_caveat_nullable_missing_sep",
            "wp_gap_memory",
            "soundness",
            defect_reproduced=repro_422,
            control_ok=ctrl_422,
            crash=(rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} status_A={st_422} sep_rejected={has_unknown_422}",
            control_detail=f"exit={cc} sep_rejected={('Unknown' in co) and ('To be validated' in co)}",
        )

        # 2. #423: Cvalues.subset union inclusion
        rc, ro, rto = _run(["frama-c", *WP5, "bug_subset_union.c", "-then", "-report"], cwd=work)
        cc, co, cto = _run(["frama-c", *WP5, "ctl_subset_union.c", "-then", "-report"], cwd=work)
        st_423 = _prop_status(ro, "Post-condition 'F'")
        st_423_c = _prop_status(co, "Post-condition 'F'")
        add_case(
            423,
            "bug_wp_subset_union",
            "wp_gap_logic",
            "soundness",
            defect_reproduced=_is_valid(st_423),
            control_ok=(cc == 0) and (not _is_valid(st_423_c)) and (not _has_crash(cc, co)),
            crash=(rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} status_F={st_423}",
            control_detail=f"exit={cc} status_F={st_423_c}",
        )

        # 3. #424: LogicSemantics.Ppointer_comparable
        rc, ro, rto = _run(["frama-c", *WP5, "bug_ptr_comparable.c", "-then", "-report"], cwd=work)
        cc, co, cto = _run(["frama-c", *WP5, "ctl_ptr_comparable.c", "-then", "-report"], cwd=work)
        st_424_f = _prop_status(ro, "Post-condition 'F'")
        st_424_oob = _prop_status(ro, "Post-condition 'OOB'")
        st_424_c = _prop_status(co, "Post-condition 'F'")
        repro_424 = (
            (_is_valid(st_424_f) and _is_valid(st_424_oob))
            if is_native
            else (_is_valid(st_424_f) or _is_valid(st_424_oob))
        )
        add_case(
            424,
            "bug_wp_pointer_comparable",
            "wp_gap_logic",
            "soundness",
            defect_reproduced=repro_424,
            control_ok=(cc == 0) and (not _is_valid(st_424_c)) and (not _has_crash(cc, co)),
            crash=(rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} status_F={st_424_f} status_OOB={st_424_oob}",
            control_detail=f"exit={cc} status_F={st_424_c}",
        )

        # 4. #425: TacBitrange.land_leq ~positive:false
        rc1, ro1, rto1 = _run(
            [
                "frama-c",
                "-no-unicode",
                "-wp",
                "bug_bitrange_zero.c",
                "-wp-prover",
                "script,alt-ergo",
                "-wp-session",
                "s",
                "-wp-timeout",
                "5",
                "-wp-cache",
                "none",
                "-then",
                "-report",
            ],
            cwd=tac_dir,
        )
        rc2, ro2, rto2 = _run(
            [
                "frama-c",
                "-no-unicode",
                "-wp",
                "bug_bitrange_neg.c",
                "-wp-prover",
                "script,alt-ergo",
                "-wp-session",
                "s",
                "-wp-timeout",
                "5",
                "-wp-cache",
                "none",
                "-then",
                "-report",
            ],
            cwd=tac_dir,
        )
        cc1, co1, cto1 = _run(
            [
                "frama-c",
                "-no-unicode",
                "-wp",
                "ctl_bitrange_zero.c",
                "-wp-prover",
                "alt-ergo,z3,cvc5",
                "-wp-timeout",
                "5",
                "-wp-cache",
                "none",
                "-then",
                "-report",
            ],
            cwd=tac_dir,
        )
        cc2, co2, cto2 = _run(
            [
                "frama-c",
                "-no-unicode",
                "-wp",
                "ctl_bitrange_neg.c",
                "-wp-prover",
                "alt-ergo,z3,cvc5",
                "-wp-timeout",
                "5",
                "-wp-cache",
                "none",
                "-then",
                "-report",
            ],
            cwd=tac_dir,
        )
        st_425_a = _prop_status(ro1, "Post-condition 'A'")
        st_425_b = _prop_status(ro2, "Post-condition 'B'")
        st_425_ca = _prop_status(co1, "Post-condition 'A'")
        st_425_cb = _prop_status(co2, "Post-condition 'B'")
        repro_425 = (
            (_is_valid(st_425_a) and _is_valid(st_425_b)) if is_native else (_is_valid(st_425_a) or _is_valid(st_425_b))
        )
        ctrl_425 = (
            cc1 == 0
            and cc2 == 0
            and (not _is_valid(st_425_ca))
            and (not _is_valid(st_425_cb))
            and (not _has_crash(cc1, co1))
            and (not _has_crash(cc2, co2))
        )
        add_case(
            425,
            "bug_tac_bitrange_land_any",
            "wp_gap_logic",
            "soundness",
            defect_reproduced=repro_425,
            control_ok=ctrl_425,
            crash=(rc1 != 0)
            or (rc2 != 0)
            or _has_crash(rc1, ro1)
            or _has_crash(rc2, ro2)
            or rto1
            or rto2
            or cto1
            or cto2,
            defect_detail=f"zero_A={st_425_a} neg_B={st_425_b}",
            control_detail=f"ctl_zero_A={st_425_ca} ctl_neg_B={st_425_cb}",
        )

        # 5. #426: wpRTE special float status check
        rc1, ro1, rto1 = _run(
            [
                "frama-c",
                "bug_wprte_special_float.c",
                "-warn-special-float",
                "none",
                "-rte",
                "-rte-float-to-int",
                "-then",
                "-no-rte",
                "-warn-special-float",
                "non-finite",
                *WP5,
                "-wp-rte",
                "-then",
                "-print",
            ],
            cwd=work,
        )
        rc2, ro2, rto2 = _run(
            [
                "frama-c",
                "-no-unicode",
                "bug_wprte_special_float.c",
                "-warn-special-float",
                "none",
                "-rte",
                "-rte-float-to-int",
                "-then",
                "-no-rte",
                "-warn-special-float",
                "non-finite",
                "-wp",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            cwd=work,
        )
        cc, co, cto = _run(
            [
                "frama-c",
                "ctl_wprte_special_float.c",
                "-warn-special-float",
                "non-finite",
                *WP5,
                "-wp-rte",
                "-then",
                "-print",
            ],
            cwd=work,
        )
        missing_guard_annot = "is_nan_or_infinite" not in ro1
        missing_warn = "Missing RTE guards" not in ro2
        repro_426 = (missing_guard_annot and missing_warn) if is_native else (missing_guard_annot or missing_warn)
        ctrl_426 = cc == 0 and ("is_nan_or_infinite" in co) and (not _has_crash(cc, co))
        add_case(
            426,
            "bug_wprte_special_float_status",
            "wp_gap_logic",
            "soundness",
            defect_reproduced=repro_426,
            control_ok=ctrl_426,
            crash=(rc1 != 0) or (rc2 != 0) or _has_crash(rc1, ro1) or _has_crash(rc2, ro2) or rto1 or rto2 or cto,
            defect_detail=f"has_guard={not missing_guard_annot} has_warn={not missing_warn}",
            control_detail=f"exit={cc} has_guard={'is_nan_or_infinite' in co}",
        )

        # 6. #427: RefUsage.param ByAddr abort
        rc, ro, rto = _run(["frama-c", "bug_refusage_param_byaddr.c", *WP10, "-then", "-report"], cwd=work)
        cc, co, cto = _run(["frama-c", "ctl_refusage_param_byaddr.c", *WP10, "-then", "-report"], cwd=work)
        st_427 = _prop_status(ro, "Assertion 'A'")
        st_427_c = _prop_status(co, "Assertion 'A'")
        abort_427 = (rc != 0) and ("Address of logic value" in ro)
        repro_427 = abort_427 if is_native else (rc != 0 or ("Address of logic value" in ro) or _is_valid(st_427))
        ctrl_427 = cc == 0 and (not _is_valid(st_427_c)) and (not _has_crash(cc, co))
        add_case(
            427,
            "bug_refusage_param_byaddr",
            "wp_gap_memory",
            "crash",
            defect_reproduced=repro_427,
            control_ok=ctrl_427,
            crash=(not is_native) and ((rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto),
            defect_detail=f"exit={rc} abort={'Address of logic value' in ro} status_A={st_427}",
            control_detail=f"exit={cc} status_A={st_427_c}",
        )

        # 7. #428: Why3Import.lt_of_ts recursive Ddata
        rc, ro, rto = _run(
            ["frama-c", "bug_why3import_rec.c", *WP5, "-wp-library", ".", "-then", "-report"],
            cwd=work,
        )
        cc, co, cto = _run(
            ["frama-c", "ctl_why3import.c", *WP5, "-wp-library", ".", "-then", "-report"],
            cwd=work,
        )
        st_428 = _prop_status(ro, "Post-condition 'A'")
        st_428_c = _prop_status(co, "Post-condition 'A'")
        repro_428 = (
            ((rc != 0) and ("already defined" in ro))
            if is_native
            else ((rc != 0) or ("already defined" in ro) or (not _is_valid(st_428)))
        )
        ctrl_428 = cc == 0 and _is_valid(st_428_c) and (not _has_crash(cc, co))
        add_case(
            428,
            "bug_why3import_recursive_ddata",
            "wp_gap_import_driver",
            "crash",
            defect_reproduced=repro_428,
            control_ok=ctrl_428,
            crash=(not is_native) and ((rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto),
            defect_detail=f"exit={rc} dup={'already defined' in ro} status_A={st_428}",
            control_detail=f"exit={cc} status_A={st_428_c}",
        )

        # 8. #429: driver.ml BOOLEAN kind mapping
        rc, ro, rto = _run(
            ["frama-c", "bug_drv.c", *WP5, "-wp-driver", "bug_drv.driver", "-then", "-report"],
            cwd=work,
        )
        cc, co, cto = _run(
            ["frama-c", "ctl_drv.c", *WP5, "-wp-driver", "ctl_drv.driver", "-then", "-report"],
            cwd=work,
        )
        st_429 = _prop_status(ro, "Post-condition 'A'")
        st_429_c = _prop_status(co, "Post-condition 'A'")
        undef_429 = "Builtin my_not undefined with signature (bool)" in ro
        repro_429 = (undef_429 and (not _is_valid(st_429))) if is_native else (undef_429 or (not _is_valid(st_429)))
        ctrl_429 = cc == 0 and _is_valid(st_429_c) and (not _has_crash(cc, co))
        add_case(
            429,
            "bug_driver_boolean_kind",
            "wp_gap_import_driver",
            "bug",
            defect_reproduced=repro_429,
            control_ok=ctrl_429,
            crash=(rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} undef={undef_429} status_A={st_429}",
            control_detail=f"exit={cc} status_A={st_429_c}",
        )

        # 9. #288: Typed root cause of \from \nothing
        rc, ro, rto = _run(["frama-c", "bug_wp_from_nothing_typed.c", *WP10, "-then", "-report"], cwd=work)
        cc, co, cto = _run(
            ["frama-c", "ctl_wp_from_nothing_typed.c", *WP10, "-wp-model", "Typed+raw", "-then", "-report"],
            cwd=work,
        )
        st_288 = _prop_status(ro, "Assertion 'A'")
        st_288_c = _prop_status(co, "Assertion 'A'")
        add_case(
            288,
            "bug_wp_from_nothing_typed",
            "wp_gap_memory",
            "soundness",
            defect_reproduced=_is_valid(st_288),
            control_ok=(cc == 0) and (not _is_valid(st_288_c)) and (not _has_crash(cc, co)),
            crash=(rc != 0) or _has_crash(rc, ro) or _has_crash(cc, co) or rto or cto,
            defect_detail=f"exit={rc} status_A={st_288}",
            control_detail=f"exit={cc} status_A={st_288_c}",
        )

    defect_pass = sum(1 for c in cases if c["defect_pass"])
    control_pass = sum(1 for c in cases if c["control_pass"])
    all_passed = len(cases) == 9 and defect_pass == 9 and control_pass == 9 and (is_native or total_crashes == 0)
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
    nat_replay = json.loads((out_dir / "native/wp_gap_v9_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/wp_gap_v9_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/wp_gap_v9_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    wp_v8_path = out_dir / "patched/wp_v8_replay.json"
    wp_v8_summary = None
    wp_v8_ok = True
    if wp_v8_path.exists():
        v8_data = json.loads(wp_v8_path.read_text(encoding="utf-8"))
        wp_v8_ok = bool(v8_data.get("all_passed", False)) and v8_data.get("crashes", 1) == 0
        wp_v8_summary = {
            "total": v8_data.get("total_cases", 0),
            "fixed": v8_data.get("defect_pass", 0),
            "controls_passed": v8_data.get("control_pass", 0),
            "crashes": v8_data.get("crashes", 0),
            "all_passed": wp_v8_ok,
        }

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

    overall_passed = (
        comp["passed"]
        and nat_replay["all_passed"]
        and pat_replay["all_passed"]
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and wp_v8_ok
        and non_eva_ok
    )

    report = {
        "passed": overall_passed,
        "core": "WpGap_core",
        "library": "frama-c.verified_wp_gap_cores",
        "stack_layers": 12,
        "v9a_defects_wired": 9,
        "build_seconds": build_seconds,
        "composition": comp,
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
        "wp_full_v8_nonregression": wp_v8_summary,
        "non_eva_wp_nonregression": non_eva_wp_summary,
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
        f"wp_v8={wp_v8_summary} non_eva_wp={non_eva_wp_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: wp_gap_v9_report.py <check-composition|replay|report> ...", file=sys.stderr)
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
