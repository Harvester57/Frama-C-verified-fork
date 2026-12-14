#!/usr/bin/env python3
"""Offline validation, composition & anti-dummy-glue audit, replay (CLI C
reproducers + compiled OCaml dynamic probes), ptests comparison, non-regression
aggregation, and report generator for dropin-integration/glue_v10_patch/
(Layer v10b applied additively on top of the 14-layer 50-core stack in
Frama-C 35.0~~dev).
"""

from __future__ import annotations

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

GLUE_V10_SUBPATCHES: tuple[str, ...] = (
    "rte_glue_v10",
    "wp_tac_glue_v10",
    "cil_acsl_glue_v10",
    "kernel_180_fix",
    "parser_v4_glue_v10",
    "kernelspec_fps_v4_glue_v10",
    "ksa_v6_glue_v10",
    "taint_engine_glue_v10",
)

FORBIDDEN_EXACT_FILES: frozenset[str] = frozenset(
    {
        "src/lib/utils/hptmap.ml",
        "src/lib/utils/hptset.ml",
    }
)

FORBIDDEN_PATH_PREFIXES: tuple[str, ...] = ("plugins/verified_eva_domains/",)

UPGRADED_NON_EVA_ISSUES: tuple[int, ...] = (
    192,
    193,
    194,
    195,
    199,
    200,
    210,
    231,
    232,
    233,
    236,
    239,
    243,
)

EXPECTED_NON_EVA_ISSUES: tuple[int, ...] = (
    162,
    165,
    192,
    193,
    194,
    195,
    196,
    197,
    199,
    200,
    201,
    202,
    210,
    211,
    221,
    231,
    232,
    233,
    235,
    236,
    237,
    238,
    239,
    240,
    243,
    244,
    245,
    282,
    298,
)

EXPECTED_V4_ISSUES: tuple[int, ...] = (
    *range(212, 216),
    *range(222, 227),
    *range(299, 342),
)

EXPECTED_V6_ISSUES: tuple[int, ...] = tuple(range(378, 416))

EXTRACTED_CORES: tuple[tuple[str, str], ...] = (
    ("Rte_core", "rte-verified/rocq/extracted/rte_core_rocq"),
    ("WpVc_core", "wp-vc-verified/rocq/extracted/wp_vc_core_rocq"),
    ("Cil_core", "cil-verified/rocq/extracted/cil_core_rocq"),
    ("AcslTyping_core", "acsl-typing-verified/rocq/extracted/acsl_typing_core_rocq"),
    ("CilTransform_core", "cil-transform-verified/rocq/extracted/cil_transform_core_rocq"),
    ("Parser_core", "parser-verified/rocq/extracted/parser_core_rocq"),
    ("KernelSpec_core", "kernel-spec-verified/rocq/extracted/kernel_spec_core_rocq"),
    ("FromPdgSlicing_core", "from-pdg-slicing-verified/rocq/extracted/from_pdg_slicing_core_rocq"),
    ("KernelStdlibAux_core", "kernel-stdlib-aux-verified/rocq/extracted/kernel_stdlib_aux_core_rocq"),
    ("Taint_core", "taint-verified/rocq/extracted/taint_core_rocq"),
)

# Expected live Rocq symbols per sub-patch (synchronized with worker patches).
EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH: dict[str, list[str]] = {
    "rte_glue_v10": [
        "Rte_core_rocq",
        "api_cast_node",
        "api_f2i",
        "ik_bits",
        "api_f64_of_bits",
        "api_f32_of_bits",
        "api_create_pred",
        "api_lval_assertion",
    ],
    "wp_tac_glue_v10": [
        "Wp_vc_core_rocq",
        "api_tac_compute_ite",
        "api_tac_split",
        "api_tac_nf_xor",
    ],
    "cil_acsl_glue_v10": [
        "Cil_core_rocq",
        "eval_unop",
        "eval_binop",
        "fold_strict",
        "never_ub",
        "fold_bin",
        "conv_ik",
        "Acsl_typing_core_rocq",
        "api_numeric_coerce",
        "q_of_mant_exp",
        "dec_value",
        "inject_Z",
        "api_is_same_behavior",
        "Cil_transform_core_rocq",
        "api_lower",
        "api_collapse",
    ],
    "kernel_180_fix": [
        "find_matching_predicate",
    ],
    "parser_v4_glue_v10": [
        "step_pc_state",
        "PC.ATokRParen",
        "PC.ATokLParen",
    ],
    "kernelspec_fps_v4_glue_v10": [
        "Usable_emitter.hash",
        "max_nodes = 1024",
        "Fps_rocq.api_cfg_preds",
    ],
    "ksa_v6_glue_v10": [
        "api_var_printf_s_precond_plan",
        "api_var_scanf_init_plan",
    ],
    "taint_engine_glue_v10": [
        "exception Not_found -> true",
    ],
}

# CLI C reproducers and paired controls (populated/synced with worker reproducers).
CLI_CASES: list[dict[str, Any]] = [
    {
        "id": "kernel-180-formal-private",
        "issue": 180,
        "core": "Kernel_translate_lightweight",
        "subpatch": "kernel_180_fix",
        "failure_class": "crash",
        "rocq_symbols": [],
        "defects": [
            {
                "file": "cil_acsl_180/180_formal_private_crash.c",
                "args": ["-eva", "-eva-secure-flow"],
                "native_check": {
                    "rc": 125,
                    "must_contain": ["translate_lightweight.ml"],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": ["[eva:secure-flow:direct]"],
                    "must_not_contain": ["Assertion failed", "Assert_failure"],
                },
            }
        ],
        "controls": [
            {
                "file": "cil_acsl_180/ctl_180_global_local_declspec.c",
                "args": ["-eva", "-eva-secure-flow"],
                "check": {
                    "rc": 0,
                    "must_not_contain": ["Assertion failed", "Assert_failure", "[eva:secure-flow:direct]"],
                },
            }
        ],
    },
    {
        "id": "kernel-180-formal-public",
        "issue": 180,
        "core": "Kernel_translate_lightweight",
        "subpatch": "kernel_180_fix",
        "failure_class": "crash",
        "rocq_symbols": [],
        "defects": [
            {
                "file": "cil_acsl_180/180_formal_public_crash.c",
                "args": ["-eva", "-eva-secure-flow", "-print"],
                "native_check": {
                    "rc": 125,
                    "must_contain": ["translate_lightweight.ml"],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": ["requires non_null_ptr(p);", "[eva:secure-flow:direct]"],
                    "must_not_contain": ["Assertion failed", "Assert_failure"],
                },
            }
        ],
        "controls": [
            {
                "file": "cil_acsl_180/ctl_180_global_local_declspec.c",
                "args": ["-eva", "-eva-secure-flow", "-print"],
                "check": {
                    "rc": 0,
                    "must_contain": ["requires my_ok(p);"],
                    "must_not_contain": ["Assertion failed", "Assert_failure", "[eva:secure-flow:direct]"],
                },
            }
        ],
    },
    {
        "id": "kernelspec-stale-status-after-tuning-revert",
        "issue": "bug_stale_status_after_tuning_revert",
        "core": "KernelSpec_core",
        "subpatch": "kernelspec_fps_v4_glue_v10",
        "failure_class": "soundness",
        "rocq_symbols": ["Usable_emitter.hash"],
        "defects": [
            {
                "file": "v4_v6_engine/repro_stale_status.c",
                "args": ["-eva", "-main", "m1"],
                "args_after_file": [
                    "-then",
                    "-eva-slevel",
                    "40",
                    "-then",
                    "-eva-slevel",
                    "0",
                    "-then",
                    "-main",
                    "m2",
                    "-then",
                    "-report",
                ],
                "native_check": {
                    "rc": 0,
                    "must_contain": [
                        "Assertions 1 valid 0 unknown 0 invalid 1 total",
                        "[ Dead ]",
                    ],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": [
                        "Assertions 0 valid 1 unknown 0 invalid 1 total",
                    ],
                    "must_not_contain": [
                        "Assertions 1 valid",
                        "[ Dead ]",
                    ],
                },
            }
        ],
        "controls": [
            {
                "file": "v4_v6_engine/repro_stale_status.c",
                "args": ["-eva", "-main", "m1"],
                "args_after_file": ["-then", "-main", "m2", "-then", "-report"],
                "check": {
                    "rc": 0,
                    "must_contain": [
                        "Assertions 0 valid 1 unknown 0 invalid 1 total",
                    ],
                    "must_not_contain": [
                        "Assertions 1 valid",
                        "[ Dead ]",
                    ],
                },
            }
        ],
    },
    {
        "id": "ksa-412-symbolic-variadic-plans",
        "issue": 412,
        "core": "KernelStdlibAux_core",
        "subpatch": "ksa_v6_glue_v10",
        "failure_class": "soundness",
        "rocq_symbols": [
            "Kernel_stdlib_aux_core_rocq.api_var_printf_s_precond_plan",
            "Kernel_stdlib_aux_core_rocq.api_var_scanf_init_plan",
        ],
        "defects": [
            {
                "file": "v4_v6_engine/412_printf_prec_and_scanf_init.c",
                "args": ["-print"],
                "native_check": {
                    "rc": 0,
                    "must_contain": [r"\initialized(param1)"],
                    "must_not_contain": [r"\result <= 0 || \initialized(param0)"],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": [
                        r"ensures \result <= 0 || \initialized(param0);",
                        r"ensures \result <= 1 || \initialized(param2);",
                        "valid_read_nstring",
                        "valid_read_string",
                    ],
                    "must_not_contain": [r"\initialized(param1)"],
                },
            }
        ],
        "controls": [
            {
                "file": "v4_v6_engine/339_nested_parens_ternary.c",
                "args": ["-print"],
                "check": {
                    "rc": 0,
                    "must_contain": ["behavior b_true:", "behavior b_false:"],
                },
            }
        ],
    },
]

# Compiled .cmxs OCaml API probes loaded via `frama-c -no-unicode -load-module <probe.cmxs>`.
CMXS_PROBES: list[dict[str, Any]] = [
    {
        "name": "cil_acsl_glue_probe",
        "file": "cil_acsl_180/cil_acsl_glue_probe.ml",
        "env_var": "CIL_ACSL_PROBE_OUT",
        "packages": "frama-c.kernel,frama-c.verified_non_eva_cores,zarith",
        "core": "Cil_core+AcslTyping_core+CilTransform_core",
        "subpatch": "cil_acsl_glue_v10",
        "patched_only": True,
        "schema": "sound_object",
        "expected_observed": "6/6_ok",
    },
    {
        "name": "v4_v6_engine_framac_probe",
        "file": "v4_v6_engine/v4_v6_engine_framac_probe.ml",
        "packages": "frama-c.kernel,frama-c-eva.core,zarith",
        "core": "KernelSpec_core+Taint_core",
        "subpatch": "kernelspec_fps_v4_glue_v10,taint_engine_glue_v10",
        "patched_only": True,
        "schema": "stdout_markers",
        "must_contain": [
            "v4_v6_engine_framac_probe: #212_100_node_cycle=OK (Valid_under_hyp)",
            "v4_v6_engine_framac_probe: #48_not_found_must_merge=OK (true)",
        ],
    },
]

# Standalone OCaml dynamic probes compiled against installed verified core libraries
# (run in patched mode; skipped in native mode before verified core libraries exist).
STANDALONE_PROBES: list[dict[str, Any]] = [
    {
        "name": "rte_wp_glue_probe",
        "file": "rte_wp/rte_wp_glue_probe.ml",
        "subpatch": "rte_glue_v10,wp_tac_glue_v10",
        "packages": "zarith,frama-c.verified_non_eva_cores",
        "ok_marker": "RTE_WP_GLUE_7_OF_7=OK",
    },
    {
        "name": "v4_v6_engine_glue_probe",
        "file": "v4_v6_engine/v4_v6_engine_glue_probe.ml",
        "subpatch": "parser_v4_glue_v10,kernelspec_fps_v4_glue_v10,ksa_v6_glue_v10,taint_engine_glue_v10",
        "packages": "frama-c.verified_v4_cores,frama-c.verified_v6_cores,frama-c.verified_engine_cores,zarith",
        "ok_marker": "v4_v6_engine_glue_probe: ALL 16 CHECKS PASSED",
    },
]

# Additional end-to-end CLI smoke controls exercised on both native and patched.
CLI_SMOKE_CONTROLS: list[dict[str, Any]] = [
    {
        "id": "parser-339-nested-parens-ternary",
        "core": "Parser_core",
        "subpatch": "parser_v4_glue_v10",
        "file": "v4_v6_engine/339_nested_parens_ternary.c",
        "args": ["-print"],
        "check": {
            "rc": 0,
            "must_contain": ["behavior b_true:", "behavior b_false:"],
            "must_not_contain": ["Assert_failure", "Fatal error"],
        },
    },
    {
        "id": "fps-316-large-cfg-nested-loop",
        "core": "FromPdgSlicing_core",
        "subpatch": "kernelspec_fps_v4_glue_v10",
        "file": "v4_v6_engine/316_large_cfg_nested_loop.c",
        "args": ["-pdg", "-main", "large_nested_loop_316"],
        "check": {
            "rc": 0,
            "must_not_contain": ["Assert_failure", "Fatal error"],
        },
    },
    {
        "id": "taint-34-partial-array",
        "core": "Taint_core",
        "subpatch": "taint_engine_glue_v10",
        "file": "v4_v6_engine/34_partial_array_taint.c",
        "args": ["-eva", "-eva-domains", "taint"],
        "args_after_file": ["-then", "-report"],
        "check": {
            "rc": 0,
            "must_match_regex": [
                r"defect[^\n]*unknown|Unknown[^\n]*'defect'",
                r"control[^\n]*valid|Valid[^\n]*'control'",
            ],
            "must_not_contain": ["Assert_failure", "Fatal error"],
        },
    },
]


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def patch_added_lines(patch_path: pathlib.Path) -> list[str]:
    added: list[str] = []
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            added.append(line[1:])
    return added


def eva_tail_v10_touched_files(root: pathlib.Path) -> set[str]:
    v10_patches = root / "dropin-integration" / "eva_tail_v10_patch" / "patches"
    files: set[str] = set()
    if v10_patches.is_dir():
        for p in sorted(v10_patches.glob("*.patch")):
            files |= patch_touched_files(p)
    return files


def audit_anti_dummy_glue(sub: str, lines: list[str]) -> list[str]:
    """Static anti-dummy-glue audit on added lines of a sub-patch."""
    errors: list[str] = []
    blob = "\n".join(lines)

    # 1. Zero `unit -> bool` constant probes (in signatures or helper bindings)
    if re.search(r"\bval\s+[a-z0-9_]+\s*:\s*unit\s*->\s*bool\b", blob):
        errors.append(f"sub-patch {sub} declares a forbidden unit -> bool constant probe")
    if re.search(r"\blet\s+[a-z0-9_]+\s*\(\s*\)\s*:\s*bool\s*=", blob):
        errors.append(f"sub-patch {sub} defines a forbidden unit -> bool constant probe")

    # 2. Zero `ignore` calls on Rocq outputs (prefix `ignore (...)` or pipe `|> ignore`)
    rocq_pat = (
        r"(?:_rocq|Rte_core|Wp_vc_core|Cil_core|Acsl_typing_core|"
        r"Cil_transform_core|Parser_core|Kernel_spec_core|"
        r"From_pdg_slicing_core|Kernel_stdlib_aux_core|Taint_core)"
    )
    ignore_rocq = [
        ln
        for ln in lines
        if re.search(rf"\bignore\s*\([^)]*{rocq_pat}", ln)
        or (re.search(rocq_pat, ln) and re.search(r"(?:\|>|\bignore\b)\s*ignore\b|\|>\s*ignore\b", ln))
    ]
    if ignore_rocq:
        errors.append(f"sub-patch {sub} ignores a Rocq output: {ignore_rocq[:3]}")

    # 3. Zero hardcoded dummy witnesses (`let _ = <rocq call>` discarding return value)
    dummy_witness = [
        ln
        for ln in lines
        if re.search(rf"\blet\s+_\s*=\s*.*{rocq_pat}", ln)
        or re.search(r"\bdummy_witness\b|\bconstant_probe\b|\bprobe_only\b", ln, flags=re.IGNORECASE)
    ]
    if dummy_witness:
        errors.append(
            f"sub-patch {sub} contains a hardcoded dummy witness or discarded Rocq result: {dummy_witness[:3]}"
        )

    # 4. Zero dead-coded branches (`then X else X`)
    for m in re.finditer(r"\bthen\s+(\S+)\s+else\s+(\S+)", blob):
        if m.group(1) == m.group(2):
            errors.append(f"sub-patch {sub} has dead-coded branch: {m.group(0)}")

    return errors


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    glue_dir = root / "dropin-integration" / "glue_v10_patch"
    patches_dir = glue_dir / "patches"

    eva_v10_files = eva_tail_v10_touched_files(root)
    subpatch_files: dict[str, list[str]] = {}
    all_glue_files: set[str] = set()
    added_by_sub: dict[str, list[str]] = {}
    errors: list[str] = []

    for sub in GLUE_V10_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        raw = p.read_bytes()
        if b"\r" in raw:
            errors.append(f"CRLF detected in {p}")
        fs = patch_touched_files(p)
        if not fs:
            errors.append(f"empty patch: {p}")
        overlap = all_glue_files & fs
        if overlap:
            errors.append(f"overlap between glue_v10 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if f in FORBIDDEN_EXACT_FILES:
                errors.append(f"sub-patch {sub} touches forbidden file: {f}")
            if any(f.startswith(pref) for pref in FORBIDDEN_PATH_PREFIXES):
                errors.append(f"sub-patch {sub} touches forbidden prefix: {f}")
            if f in eva_v10_files:
                errors.append(f"sub-patch {sub} overlaps eva_tail_v10_patch file: {f}")
            if f == "dune" or f.endswith("/dune"):
                errors.append(f"sub-patch {sub} touches forbidden dune file: {f}")
        all_glue_files |= fs
        subpatch_files[sub] = sorted(fs)
        added_by_sub[sub] = patch_added_lines(p)

    # Anti-dummy-glue and live-symbol audit on every sub-patch
    for sub, lines in added_by_sub.items():
        errors.extend(audit_anti_dummy_glue(sub, lines))
        blob = "\n".join(lines)
        for sym in EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH.get(sub, []):
            if sym not in blob:
                errors.append(f"sub-patch {sub} missing expected live Rocq symbol: {sym}")

    # Zero vendored extracted/OCaml files or dune files under dropin-integration/glue_v10_patch/
    vendored_rocq = [str(p.relative_to(root)) for p in glue_dir.rglob("*_rocq.ml*")]
    if vendored_rocq:
        errors.append(f"vendored extracted files forbidden in glue_v10_patch: {vendored_rocq}")
    repro_root = glue_dir / "reproducers"
    non_repro_ml = [
        str(p.relative_to(root))
        for p in glue_dir.rglob("*")
        if p.is_file() and p.suffix in (".ml", ".mli") and repro_root not in p.parents
    ]
    if non_repro_ml:
        errors.append(f"vendored .ml/.mli files outside reproducers/ forbidden: {non_repro_ml}")
    dune_files = [str(p.relative_to(root)) for p in glue_dir.rglob("*dune*")]
    if dune_files:
        errors.append(f"glue_v10_patch must introduce no dune files: {dune_files}")

    # LF line endings across all text files in glue_v10_patch/
    for p in sorted(glue_dir.rglob("*")):
        if p.is_file() and p.suffix in (".sh", ".py", ".json", ".md", ".patch", ".c", ".h", ".ml", ".mli"):
            if b"\r" in p.read_bytes():
                errors.append(f"CRLF detected in {p.relative_to(root)}")

    # Verify extracted core hygiene across all 10 verified cores called by glue_v10
    hygiene: dict[str, dict[str, int]] = {}
    for cname, stem in EXTRACTED_CORES:
        ml = root / f"{stem}.ml"
        mli = root / f"{stem}.mli"
        if not ml.exists() or not mli.exists():
            errors.append(f"missing extracted core for {cname}: {stem}")
            continue
        ml_txt = ml.read_text(encoding="utf-8")
        mli_txt = mli.read_text(encoding="utf-8")
        combined = ml_txt + "\n" + mli_txt
        counts = {
            "obj_magic": len(re.findall(r"\bObj\.magic\b", combined)),
            "assert_false": len(re.findall(r"\bassert\s+false\b", combined)),
            "phys_eq": len(re.findall(r" == ", combined)),
            "mutable_ref": len(re.findall(r"\bref\b|:=", combined)),
            "ml_lines": len(ml_txt.splitlines()),
            "mli_lines": len(mli_txt.splitlines()),
        }
        hygiene[cname] = counts
        for k in ("obj_magic", "assert_false", "phys_eq", "mutable_ref"):
            if counts[k] != 0:
                errors.append(f"hygiene violation in {cname}: {k}={counts[k]}")

    # Verify all referenced reproducer, control, probe, and smoke files exist and are LF-only
    referenced_repros: set[str] = set()
    for case in CLI_CASES:
        for entry in case["defects"]:
            referenced_repros.add(entry["file"])
        for entry in case["controls"]:
            referenced_repros.add(entry["file"])
    for probe in CMXS_PROBES:
        referenced_repros.add(probe["file"])
    for probe in STANDALONE_PROBES:
        referenced_repros.add(probe["file"])
    for smoke in CLI_SMOKE_CONTROLS:
        referenced_repros.add(smoke["file"])
    for rel in sorted(referenced_repros):
        rp = repro_root / rel
        if not rp.is_file():
            errors.append(f"missing reproducer/control/probe file: {rp}")
        elif b"\r" in rp.read_bytes():
            errors.append(f"CRLF detected in reproducer file: {rp}")

    total_expected_syms = sum(len(v) for v in EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH.values())
    missing_syms = [
        f"{sub}:{sym}"
        for sub, syms in EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH.items()
        for sym in syms
        if sym not in "\n".join(added_by_sub.get(sub, []))
    ]

    report = {
        "passed": len(errors) == 0,
        "errors": errors,
        "subpatch_count": len(GLUE_V10_SUBPATCHES),
        "total_touched_files": len(all_glue_files),
        "subpatch_files": subpatch_files,
        "eva_tail_v10_disjoint_checked": len(eva_v10_files),
        "expected_symbols_verified": total_expected_syms - len(missing_syms),
        "expected_symbols_total": total_expected_syms,
        "extracted_hygiene": hygiene,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8", newline="\n")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    print(
        f"[composition] OK: {len(GLUE_V10_SUBPATCHES)} sub-patches, "
        f"{len(all_glue_files)} touched files (0 dune files, disjoint from eva_tail_v10), "
        f"{total_expected_syms}/{total_expected_syms} live Rocq symbols verified, "
        f"all {len(EXTRACTED_CORES)} cores hygiene-clean"
    )
    return 0


def _norm(text: str) -> str:
    return " ".join(text.split())


def check_output(rc: int, out: str, spec: dict[str, Any]) -> tuple[bool, list[str]]:
    reasons: list[str] = []
    if "rc" in spec and rc != spec["rc"]:
        reasons.append(f"expected rc={spec['rc']}, got rc={rc}")
    if "rc_not" in spec and rc == spec["rc_not"]:
        reasons.append(f"expected rc!={spec['rc_not']}, got rc={rc}")
    if "rc_in" in spec and rc not in spec["rc_in"]:
        reasons.append(f"expected rc in {spec['rc_in']}, got rc={rc}")
    norm_out = _norm(out)
    for pat in spec.get("must_contain", []):
        if _norm(pat) not in norm_out:
            reasons.append(f"missing substring: {pat!r}")
    for pat in spec.get("must_not_contain", []):
        if _norm(pat) in norm_out:
            reasons.append(f"forbidden substring present: {pat!r}")
    for pat_group in spec.get("must_contain_any", []):
        if not any(_norm(p) in norm_out for p in pat_group):
            reasons.append(f"missing any of: {pat_group!r}")
    for regex in spec.get("must_match_regex", []):
        if not re.search(regex, out, flags=re.MULTILINE):
            reasons.append(f"missing regex: {regex!r}")
    for regex in spec.get("must_not_match_regex", []):
        if re.search(regex, out, flags=re.MULTILINE):
            reasons.append(f"forbidden regex matched: {regex!r}")
    return len(reasons) == 0, reasons


def _run_cmd(
    cmd: list[str],
    cwd: pathlib.Path,
    timeout: int = 60,
    extra_env: dict[str, str] | None = None,
) -> tuple[int, str]:
    env = os.environ.copy()
    if extra_env:
        env.update(extra_env)
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
            env=env,
            capture_output=True,
            text=True,
            timeout=timeout,
            check=False,
        )
        return proc.returncode, proc.stdout + proc.stderr
    except subprocess.TimeoutExpired as exc:
        out = ""
        if exc.stdout:
            out += exc.stdout if isinstance(exc.stdout, str) else exc.stdout.decode("utf-8", "replace")
        if exc.stderr:
            out += exc.stderr if isinstance(exc.stderr, str) else exc.stderr.decode("utf-8", "replace")
        return 124, out + "\n[TIMEOUT]\n"


def _ocamlfind_cmd() -> list[str]:
    return ["ocamlfind"] if shutil.which("ocamlfind") is not None else ["opam", "exec", "--", "ocamlfind"]


def run_framac_cli(
    src_file: pathlib.Path | None,
    args: list[str],
    timeout: int,
    cwd: pathlib.Path,
    extra_env: dict[str, str] | None = None,
    args_after_file: list[str] | None = None,
) -> tuple[int, str]:
    cmd = ["frama-c", "-no-unicode", *args]
    if src_file is not None:
        cmd.append(str(src_file))
    if args_after_file:
        cmd.extend(args_after_file)
    return _run_cmd(cmd, cwd=cwd, timeout=timeout, extra_env=extra_env)


def run_cmxs_probe(
    probe_spec: dict[str, Any],
    repro_root: pathlib.Path,
    work_dir: pathlib.Path,
    timeout: int = 60,
) -> list[dict[str, Any]]:
    ml_src = repro_root / probe_spec["file"]
    if not ml_src.exists():
        raise FileNotFoundError(f"missing OCaml .cmxs probe source: {ml_src}")
    stem = ml_src.stem
    local_ml = work_dir / f"{stem}.ml"
    shutil.copy2(ml_src, local_ml)
    cmxs = work_dir / f"{stem}.cmxs"
    out_json = work_dir / f"{stem}.json"

    packages = str(probe_spec.get("packages", "zarith,frama-c.kernel"))
    rc, out = _run_cmd(
        [
            *_ocamlfind_cmd(),
            "ocamlopt",
            "-shared",
            "-package",
            packages,
            "-o",
            str(cmxs),
            str(local_ml),
        ],
        cwd=work_dir,
        timeout=timeout,
    )
    if rc != 0:
        raise RuntimeError(f"failed to compile {ml_src.name} (exit={rc}):\n{out}")

    dummy_c = work_dir / "probe_dummy.c"
    if not dummy_c.exists():
        dummy_c.write_text("int main(void) { return 0; }\n", encoding="utf-8", newline="\n")

    extra_args = list(probe_spec.get("args", []))
    extra_env = {str(probe_spec["env_var"]): str(out_json)} if "env_var" in probe_spec else None
    rc, out = _run_cmd(
        ["frama-c", "-no-unicode", *extra_args, "-load-module", str(cmxs), str(dummy_c)],
        cwd=work_dir,
        timeout=timeout,
        extra_env=extra_env,
    )
    if probe_spec.get("schema") == "stdout_markers":
        ok, reasons = check_output(
            rc,
            out,
            {"rc": 0, "must_contain": list(probe_spec.get("must_contain", []))},
        )
        detail = "OK" if ok else "; ".join(reasons)
        return [
            {
                "id": str(probe_spec["name"]),
                "issue": probe_spec.get("issue", probe_spec["name"]),
                "defect_reproduced": not ok,
                "control_ok": ok,
                "crash": rc != 0,
                "defect_detail": detail,
                "control_detail": detail,
            }
        ]
    if rc != 0 or not out_json.exists():
        raise RuntimeError(f"failed to execute {cmxs.name} (exit={rc}):\n{out}")
    data = json.loads(out_json.read_text(encoding="utf-8"))
    if probe_spec.get("schema") == "sound_object":
        if not isinstance(data, dict) or "sound" not in data:
            raise RuntimeError(f"malformed sound_object probe JSON in {out_json}: {data!r}")
        obs = str(data.get("observed", ""))
        exp_obs = probe_spec.get("expected_observed")
        sound_ok = bool(data.get("sound")) and (exp_obs is None or obs == exp_obs)
        return [
            {
                "id": str(data.get("id", probe_spec["name"])),
                "issue": probe_spec.get("issue", probe_spec["name"]),
                "defect_reproduced": not sound_ok,
                "control_ok": sound_ok,
                "crash": not sound_ok,
                "defect_detail": obs,
                "control_detail": obs,
            }
        ]
    probes = data.get("probes")
    if not isinstance(probes, list):
        raise RuntimeError(f"malformed probe JSON in {out_json}: missing 'probes' list")
    return probes


def run_standalone_probe(
    probe_spec: dict[str, Any],
    repro_root: pathlib.Path,
    work_dir: pathlib.Path,
    timeout: int = 60,
) -> dict[str, Any]:
    ml_src = repro_root / probe_spec["file"]
    if not ml_src.exists():
        raise FileNotFoundError(f"missing standalone OCaml probe source: {ml_src}")
    stem = ml_src.stem
    local_ml = work_dir / f"{stem}.ml"
    shutil.copy2(ml_src, local_ml)
    exe = work_dir / f"{stem}.exe"

    packages = str(probe_spec["packages"])
    rc_build, out_build = _run_cmd(
        [
            *_ocamlfind_cmd(),
            "ocamlopt",
            "-package",
            packages,
            "-linkpkg",
            str(local_ml),
            "-o",
            str(exe),
        ],
        cwd=work_dir,
        timeout=timeout,
    )
    if rc_build != 0:
        return {
            "name": probe_spec["name"],
            "file": probe_spec["file"],
            "subpatch": probe_spec.get("subpatch", ""),
            "pass": False,
            "rc": rc_build,
            "reasons": [f"compile failed (exit={rc_build})"],
            "tail": "\n".join(out_build.splitlines()[-15:]),
        }

    rc_run, out_run = _run_cmd([str(exe)], cwd=work_dir, timeout=timeout)
    spec = dict(probe_spec.get("check", {"rc": 0}))
    if "ok_marker" in probe_spec:
        spec.setdefault("must_contain", [])
        spec["must_contain"] = [*spec["must_contain"], probe_spec["ok_marker"]]
    ok, reasons = check_output(rc_run, out_run, spec)
    return {
        "name": probe_spec["name"],
        "file": probe_spec["file"],
        "subpatch": probe_spec.get("subpatch", ""),
        "pass": ok,
        "rc": rc_run,
        "reasons": reasons,
        "tail": "\n".join(out_run.splitlines()[-15:]),
    }


def cmd_replay(root: pathlib.Path, mode: str, out_path: pathlib.Path) -> int:
    if mode not in ("native", "patched"):
        print(f"invalid mode: {mode}", file=sys.stderr)
        return 2
    repro_root = root / "dropin-integration" / "glue_v10_patch" / "reproducers"
    is_native = mode == "native"

    results: list[dict[str, Any]] = []
    standalone_results: list[dict[str, Any]] = []
    smoke_results: list[dict[str, Any]] = []
    defect_ok = 0
    control_ok = 0
    standalone_ok = 0
    smoke_ok = 0
    crashes = 0

    with tempfile.TemporaryDirectory(prefix=f"glue_v10_replay_{mode}_") as td:
        work_dir = pathlib.Path(td)

        # 1. CLI C reproducers and paired controls
        for case in CLI_CASES:
            cid = str(case["id"])
            timeout = int(case.get("timeout", 60))

            d_runs = []
            d_all_pass = True
            for d_entry in case["defects"]:
                target = repro_root / d_entry["file"]
                rc, out = run_framac_cli(
                    target,
                    list(d_entry.get("args", [])),
                    timeout,
                    work_dir,
                    d_entry.get("env"),
                    list(d_entry.get("args_after_file", [])),
                )
                expect = d_entry["native_check"] if is_native else d_entry["patched_check"]
                ok, reasons = check_output(rc, out, expect)
                if not ok:
                    d_all_pass = False
                if not is_native and rc != 0:
                    crashes += 1
                d_runs.append(
                    {
                        "file": d_entry["file"],
                        "rc": rc,
                        "pass": ok,
                        "reasons": reasons,
                        "tail": "\n".join(out.splitlines()[-12:]),
                    }
                )
            if d_all_pass:
                defect_ok += 1

            c_runs = []
            c_all_pass = True
            for c_entry in case["controls"]:
                target = repro_root / c_entry["file"]
                rc, out = run_framac_cli(
                    target,
                    list(c_entry.get("args", [])),
                    timeout,
                    work_dir,
                    c_entry.get("env"),
                    list(c_entry.get("args_after_file", [])),
                )
                ok, reasons = check_output(rc, out, c_entry["check"])
                if not ok:
                    c_all_pass = False
                if rc != 0:
                    crashes += 1
                c_runs.append(
                    {
                        "file": c_entry["file"],
                        "rc": rc,
                        "pass": ok,
                        "reasons": reasons,
                        "tail": "\n".join(out.splitlines()[-10:]),
                    }
                )
            if c_all_pass:
                control_ok += 1

            tag = "OK" if (d_all_pass and c_all_pass) else "FAIL"
            print(
                f"[{mode}] {tag:4s} {str(case['issue']):>6s} {cid:42s} "
                f"defect={d_all_pass} ({len(d_runs)}) ctrl={c_all_pass} ({len(c_runs)})"
            )
            results.append(
                {
                    "id": cid,
                    "issue": case["issue"],
                    "core": case["core"],
                    "subpatch": case["subpatch"],
                    "kind": "cli",
                    "failure_class": case.get("failure_class", "soundness"),
                    "rocq_symbols": case.get("rocq_symbols", []),
                    "defect_pass": d_all_pass,
                    "control_pass": c_all_pass,
                    "defect_runs": d_runs,
                    "control_runs": c_runs,
                }
            )

        # 2. Compiled .cmxs OCaml API probes
        for probe_spec in CMXS_PROBES:
            if is_native and probe_spec.get("patched_only", False):
                continue
            probe_entries = run_cmxs_probe(probe_spec, repro_root, work_dir)
            seen_ids: set[str] = set()
            for entry in probe_entries:
                pid = str(entry["id"])
                seen_ids.add(pid)
                repro = bool(entry["defect_reproduced"])
                ctrl = bool(entry["control_ok"])
                entry_crash = bool(entry.get("crash", False))
                d_pass = repro if is_native else ((not repro) and (not entry_crash))
                if d_pass:
                    defect_ok += 1
                if ctrl:
                    control_ok += 1
                if (not is_native) and entry_crash:
                    crashes += 1
                tag = "OK" if (d_pass and ctrl) else "FAIL"
                print(
                    f"[{mode}] {tag:4s} {str(entry.get('issue', '-')):>6s} {pid:42s} "
                    f"defect={d_pass} (repro={repro}) ctrl={ctrl}"
                )
                results.append(
                    {
                        "id": pid,
                        "issue": entry.get("issue", pid),
                        "core": probe_spec["core"],
                        "subpatch": probe_spec["subpatch"],
                        "kind": "ocaml_cmxs_probe",
                        "failure_class": entry.get("failure_class", "soundness"),
                        "rocq_symbols": entry.get("rocq_symbols", []),
                        "defect_reproduced": repro,
                        "defect_pass": d_pass,
                        "control_pass": ctrl,
                        "defect_detail": str(entry.get("defect_detail", "")),
                        "control_detail": str(entry.get("control_detail", "")),
                    }
                )
            for req_id in probe_spec.get("expected_ids", []):
                if req_id not in seen_ids:
                    raise RuntimeError(f"probe {probe_spec['name']} missing expected case id: {req_id}")

        # 3. Standalone compiled OCaml dynamic probes (patched mode only)
        for probe_spec in STANDALONE_PROBES:
            if is_native:
                standalone_results.append(
                    {
                        "name": probe_spec["name"],
                        "file": probe_spec["file"],
                        "subpatch": probe_spec.get("subpatch", ""),
                        "skipped_native": True,
                        "pass": True,
                    }
                )
                standalone_ok += 1
                print(f"[native] SKIP {'probe':>6s} {probe_spec['name']:42s} (verified core library patched-only)")
                continue
            res = run_standalone_probe(probe_spec, repro_root, work_dir, int(probe_spec.get("timeout", 60)))
            standalone_results.append(res)
            if res["pass"]:
                standalone_ok += 1
            else:
                crashes += 1
            tag = "OK" if res["pass"] else "FAIL"
            print(f"[{mode}] {tag:4s} {'probe':>6s} {probe_spec['name']:42s} pass={res['pass']} rc={res['rc']}")
            if not res["pass"]:
                print(f"       probe {probe_spec['file']} FAIL: {res['reasons']}")

        # 4. End-to-end CLI smoke controls
        for sc in CLI_SMOKE_CONTROLS:
            target = repro_root / sc["file"]
            rc, out = run_framac_cli(
                target,
                list(sc.get("args", [])),
                int(sc.get("timeout", 60)),
                work_dir,
                sc.get("env"),
                list(sc.get("args_after_file", [])),
            )
            ok, reasons = check_output(rc, out, sc["check"])
            if ok:
                smoke_ok += 1
            if rc != 0:
                crashes += 1
            tag = "OK" if ok else "FAIL"
            print(f"[{mode}] {tag:4s} {'smoke':>6s} {sc['id']:42s} pass={ok} rc={rc}")
            smoke_results.append(
                {
                    "id": sc["id"],
                    "core": sc["core"],
                    "subpatch": sc["subpatch"],
                    "file": sc["file"],
                    "rc": rc,
                    "pass": ok,
                    "reasons": reasons,
                    "tail": "\n".join(out.splitlines()[-10:]),
                }
            )

    total = len(results)
    all_passed = (
        defect_ok == total
        and control_ok == total
        and standalone_ok == len(standalone_results)
        and smoke_ok == len(smoke_results)
        and crashes == 0
        and (total > 0 or len(standalone_results) > 0)
    )
    summary = {
        "mode": mode,
        "total_cases": total,
        "defect_pass": defect_ok,
        "control_pass": control_ok,
        "standalone_probes_total": len(standalone_results),
        "standalone_probes_pass": standalone_ok,
        "standalone_probes": standalone_results,
        "cli_smoke_total": len(smoke_results),
        "cli_smoke_pass": smoke_ok,
        "cli_smoke_controls": smoke_results,
        "crashes": crashes,
        "all_passed": all_passed,
        "cases": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8", newline="\n")
    print(
        f"[{mode}] TOTAL: defects={defect_ok}/{total} controls={control_ok}/{total} "
        f"standalone_probes={standalone_ok}/{len(standalone_results)} "
        f"smoke={smoke_ok}/{len(smoke_results)} crashes={crashes}"
    )
    return 0 if all_passed else 1


def extract_tar_members(tgz_path: pathlib.Path) -> dict[str, bytes]:
    out: dict[str, bytes] = {}
    if not tgz_path.exists():
        return out
    with tarfile.open(tgz_path, "r:gz") as tf:
        for m in tf.getmembers():
            if m.isfile():
                f = tf.extractfile(m)
                if f is not None:
                    out[m.name] = f.read()
    return out


def compare_ptests(
    nat_tgz: pathlib.Path,
    pat_tgz: pathlib.Path,
    cls_path: pathlib.Path,
) -> dict[str, Any]:
    nat = extract_tar_members(nat_tgz)
    pat = extract_tar_members(pat_tgz)
    sys.path.insert(0, str(cls_path.resolve().parents[1]))
    import ptests_allowlist  # the allowlist of this layer's stack, read from the generated classification files

    classifications: dict[str, dict[str, Any]] = dict(
        ptests_allowlist.allowlist(cls_path.parent.name, cls_path.resolve().parents[1])
    )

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

    all_members = sorted(set(nat.keys()) | set(pat.keys()))
    by_case: dict[str, list[str]] = {}
    for m in all_members:
        if not (m.endswith(".res.log") or m.endswith(".err.log")):
            continue
        k = test_key(m)
        by_case.setdefault(k, []).append(m)

    identical = 0
    soundness_fixes = []
    precision_diffs = []
    unexpected = []
    by_suite: dict[str, dict[str, int]] = {}

    for k, members in sorted(by_case.items()):
        segs = k.split("/")
        if segs[0] == "plugins" and len(segs) >= 4:
            suite = "/".join(segs[:4])
        elif segs[0] == "tests" and len(segs) >= 3 and segs[1] == "variadic":
            suite = "/".join(segs[:3])
        elif len(segs) >= 2:
            suite = "/".join(segs[:2])
        else:
            suite = k
        st = by_suite.setdefault(
            suite, {"total": 0, "identical": 0, "soundness_fix": 0, "precision": 0, "unexpected": 0}
        )
        st["total"] += 1
        same = all(nat.get(m) == pat.get(m) for m in members)
        if same:
            identical += 1
            st["identical"] += 1
        else:
            info = classifications.get(k)
            if info and info.get("category") == "soundness_fix":
                soundness_fixes.append({"test": k, "reason": info.get("reason", "")})
                st["soundness_fix"] += 1
            elif info and info.get("category") == "precision":
                precision_diffs.append({"test": k, "reason": info.get("reason", "")})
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


def _summarize_non_eva(path: pathlib.Path) -> tuple[bool, dict[str, Any] | None]:
    if not path.exists():
        return False, None
    data = json.loads(path.read_text(encoding="utf-8"))
    cases: list[dict[str, Any]] = data.get("cases", [])
    defects = [c for c in cases if c.get("role") == "defect"]
    controls = [c for c in cases if c.get("role") == "control"]
    unsound_defects = [c["id"] for c in defects if not c.get("sound")]
    failed_controls = [c["id"] for c in controls if not c.get("sound")]
    crashes = sum(1 for c in cases if c.get("crash"))
    timeouts = sum(1 for c in cases if c.get("timeout"))
    sound_issues = sorted({int(c["issue"]) for c in defects if c.get("sound")})
    upgraded_sound = sorted(i for i in UPGRADED_NON_EVA_ISSUES if i in sound_issues)
    ok = (
        sound_issues == list(EXPECTED_NON_EVA_ISSUES)
        and len(upgraded_sound) == len(UPGRADED_NON_EVA_ISSUES)
        and not unsound_defects
        and not failed_controls
        and crashes == 0
        and timeouts == 0
    )
    return ok, {
        "total_cases": len(cases),
        "defect_issues_sound": len(sound_issues),
        "defect_issues_expected": len(EXPECTED_NON_EVA_ISSUES),
        "upgraded_13_issues_sound": len(upgraded_sound),
        "unsound_defects": unsound_defects,
        "failed_controls": failed_controls,
        "crashes": crashes,
        "timeouts": timeouts,
        "all_passed": ok,
    }


def _summarize_v4(path: pathlib.Path) -> tuple[bool, dict[str, Any] | None]:
    if not path.exists():
        return False, None
    data = json.loads(path.read_text(encoding="utf-8"))
    cases: list[dict[str, Any]] = data.get("cases", [])
    defects = [c for c in cases if c.get("role") == "defect"]
    controls = [c for c in cases if c.get("role") == "control"]
    unsound_defects = [c["id"] for c in defects if not c.get("sound")]
    failed_controls = [c["id"] for c in controls if not c.get("sound")]
    crashes = sum(1 for c in cases if c.get("crash"))
    timeouts = sum(1 for c in cases if c.get("timeout"))
    sound_issues = sorted({int(c["issue"]) for c in defects if c.get("sound")})
    ok = (
        sound_issues == list(EXPECTED_V4_ISSUES)
        and not unsound_defects
        and not failed_controls
        and crashes == 0
        and timeouts == 0
    )
    return ok, {
        "total_cases": len(cases),
        "defect_issues_sound": len(sound_issues),
        "defect_issues_expected": len(EXPECTED_V4_ISSUES),
        "unsound_defects": unsound_defects,
        "failed_controls": failed_controls,
        "crashes": crashes,
        "timeouts": timeouts,
        "all_passed": ok,
    }


def _summarize_v6(path: pathlib.Path) -> tuple[bool, dict[str, Any] | None]:
    if not path.exists():
        return False, None
    data = json.loads(path.read_text(encoding="utf-8"))
    cases: list[dict[str, Any]] = data.get("cases", [])
    defects = [c for c in cases if c.get("role") == "defect"]
    controls = [c for c in cases if c.get("role") == "control"]
    unsound_defects = [c["id"] for c in defects if not c.get("sound")]
    failed_controls = [c["id"] for c in controls if not c.get("sound")]
    crashes = sum(1 for c in cases if c.get("crash"))
    timeouts = sum(1 for c in cases if c.get("timeout"))
    sound_issues = sorted({int(c["issue"]) for c in defects if c.get("sound")})
    roundtrips: list[dict[str, Any]] = data.get("printer_roundtrips", [])
    rt_passed = sum(
        1
        for r in roundtrips
        if bool(r.get("passed")) or (r.get("print_rc") == 0 and bool(r.get("reparse_ok")) and bool(r.get("gcc_ok")))
    )
    scanf_n_ok = bool(data.get("scanf_percent_n_regression", {}).get("passed", False))
    ok = (
        sound_issues == list(EXPECTED_V6_ISSUES)
        and not unsound_defects
        and not failed_controls
        and crashes == 0
        and timeouts == 0
        and len(roundtrips) == 6
        and rt_passed == 6
        and scanf_n_ok
    )
    return ok, {
        "total_cases": len(cases),
        "defect_issues_sound": len(sound_issues),
        "defect_issues_expected": len(EXPECTED_V6_ISSUES),
        "printer_roundtrips_passed": rt_passed,
        "printer_roundtrips_total": len(roundtrips),
        "scanf_percent_n_passed": scanf_n_ok,
        "unsound_defects": unsound_defects,
        "failed_controls": failed_controls,
        "crashes": crashes,
        "timeouts": timeouts,
        "all_passed": ok,
    }


def _summarize_engine(root: pathlib.Path, path: pathlib.Path) -> tuple[bool, dict[str, Any] | None]:
    if not path.exists():
        return False, None
    data = json.loads(path.read_text(encoding="utf-8"))
    cases: list[dict[str, Any]] = data.get("cases", [])
    expect_path = root / "dropin-integration" / "engine_patch" / "reproducers" / "expect.json"
    expect = json.loads(expect_path.read_text(encoding="utf-8"))
    engine_exp = {c["id"]: c["expect"]["patched"] for c in expect["engine_cases"]}
    flipped_exp = {cid: v["patched"] for cid, v in expect["track1_flipped"].items()}

    mismatches: list[str] = []
    unsound_34_48: list[str] = []
    crashes = 0
    for c in cases:
        cid = str(c["id"])
        status = c.get("status")
        if c.get("crash"):
            crashes += 1
        if c.get("role") == "defect" and c.get("issue") in (34, 48) and status == "Valid":
            unsound_34_48.append(cid)
        if cid in engine_exp and status != engine_exp[cid]:
            mismatches.append(f"{cid}: expected {engine_exp[cid]}, got {status}")
        elif cid in flipped_exp and status != flipped_exp[cid]:
            mismatches.append(f"{cid}: expected {flipped_exp[cid]}, got {status}")

    ok = len(cases) == 47 and crashes == 0 and not unsound_34_48 and not mismatches
    return ok, {
        "total_cases": len(cases),
        "crashes": crashes,
        "unsound_34_48": unsound_34_48,
        "mismatches": mismatches,
        "all_passed": ok,
    }


def _summarize_eva_tail_v10(path: pathlib.Path) -> tuple[bool, dict[str, Any] | None]:
    if not path.exists():
        return False, None
    data = json.loads(path.read_text(encoding="utf-8"))
    ok = (
        bool(data.get("all_passed", False))
        and data.get("total_cases") == 12
        and data.get("defect_pass") == 12
        and data.get("control_pass") == 12
        and data.get("crashes") == 0
    )
    return ok, {
        "total_cases": data.get("total_cases", 0),
        "fixed": data.get("defect_pass", 0),
        "controls_passed": data.get("control_pass", 0),
        "cli_smoke_pass": data.get("cli_smoke_pass", 0),
        "cli_smoke_total": data.get("cli_smoke_total", 0),
        "crashes": data.get("crashes", 0),
        "all_passed": ok,
    }


def cmd_report(root: pathlib.Path, out_dir: pathlib.Path, out_json: pathlib.Path) -> int:
    comp = json.loads((out_dir / "composition_check.json").read_text(encoding="utf-8"))
    nat_replay = json.loads((out_dir / "native/glue_v10_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/glue_v10_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/glue_v10_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    non_eva_ok, non_eva_summary = _summarize_non_eva(out_dir / "patched/non_eva_replay.json")
    v4_ok, v4_summary = _summarize_v4(out_dir / "patched/v4_replay.json")
    v6_ok, v6_summary = _summarize_v6(out_dir / "patched/v6_replay.json")
    engine_ok, engine_summary = _summarize_engine(root, out_dir / "patched/engine_replay.json")
    eva_v10_ok, eva_v10_summary = _summarize_eva_tail_v10(out_dir / "patched/eva_tail_v10_replay.json")

    overall_passed = (
        bool(comp["passed"])
        and bool(nat_replay["all_passed"])
        and bool(pat_replay["all_passed"])
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and non_eva_ok
        and v4_ok
        and v6_ok
        and engine_ok
        and eva_v10_ok
    )

    report = {
        "passed": overall_passed,
        "layer": "glue_v10_patch",
        "stack_layer": "v10b",
        "core_count": 50,
        "new_library_cores": [],
        "upgraded_non_eva_issues": list(UPGRADED_NON_EVA_ISSUES),
        "build_seconds": build_seconds,
        "composition": comp,
        "native_replay": {
            "total_cases": nat_replay["total_cases"],
            "reproduced": nat_replay["defect_pass"],
            "controls_passed": nat_replay["control_pass"],
            "standalone_probes_total": nat_replay.get("standalone_probes_total", 0),
            "standalone_probes_pass": nat_replay.get("standalone_probes_pass", 0),
            "cli_smoke_total": nat_replay.get("cli_smoke_total", 0),
            "cli_smoke_pass": nat_replay.get("cli_smoke_pass", 0),
            "all_passed": nat_replay["all_passed"],
        },
        "patched_replay": {
            "total_cases": pat_replay["total_cases"],
            "fixed": pat_replay["defect_pass"],
            "controls_passed": pat_replay["control_pass"],
            "standalone_probes_total": pat_replay.get("standalone_probes_total", 0),
            "standalone_probes_pass": pat_replay.get("standalone_probes_pass", 0),
            "standalone_probes": pat_replay.get("standalone_probes", []),
            "cli_smoke_total": pat_replay.get("cli_smoke_total", 0),
            "cli_smoke_pass": pat_replay.get("cli_smoke_pass", 0),
            "crashes": pat_replay["crashes"],
            "all_passed": pat_replay["all_passed"],
        },
        "non_regression": {
            "non_eva_patch": non_eva_summary,
            "v4_patch": v4_summary,
            "v6_patch": v6_summary,
            "engine_patch": engine_summary,
            "eva_tail_v10_patch": eva_v10_summary,
        },
        "ptests": ptests,
        "cases": pat_replay["cases"],
    }
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8", newline="\n")
    print(
        f"[report] passed={overall_passed} "
        f"native_repro={nat_replay['defect_pass']}/{nat_replay['total_cases']} "
        f"patched_fixed={pat_replay['defect_pass']}/{pat_replay['total_cases']} "
        f"standalone_probes={pat_replay.get('standalone_probes_pass', 0)}/{pat_replay.get('standalone_probes_total', 0)} "
        f"ptests={ptests['identical']}/{ptests['total']} identical "
        f"(soundness={len(ptests['soundness_fixes'])}, prec={len(ptests['precision_diffs'])}, "
        f"unexpected={len(ptests['unexpected'])}) "
        f"non_reg=(non_eva={non_eva_ok}, v4={v4_ok}, v6={v6_ok}, engine={engine_ok}, eva_v10={eva_v10_ok})"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: glue_v10_report.py <check-composition|replay|report> ...", file=sys.stderr)
        return 2
    cmd = sys.argv[1]
    if cmd == "check-composition" and len(sys.argv) == 4:
        return cmd_check_composition(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]))
    if cmd == "replay" and len(sys.argv) == 5:
        return cmd_replay(pathlib.Path(sys.argv[2]), sys.argv[3], pathlib.Path(sys.argv[4]))
    if cmd == "report" and len(sys.argv) == 5:
        return cmd_report(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]), pathlib.Path(sys.argv[4]))
    print(f"unknown or malformed command: {sys.argv[1:]}", file=sys.stderr)
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
