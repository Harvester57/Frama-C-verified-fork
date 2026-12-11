#!/usr/bin/env python3
"""Offline validation, composition & anti-dummy-glue audit, live replay (compiled
OCaml API probe + C99 Eva reproducers), ptests comparison, and report helper
for dropin-integration/kernel_v11_patch/ (Layer 16, Track 2 complete wiring of
all 10 files under src/kernel/services/abstract_interp/).
"""

from __future__ import annotations

import argparse
import json
import pathlib
import re
import subprocess
import sys
import tarfile
from typing import Any

SUBPATCHES: tuple[str, ...] = (
    "int_interval_v11",
    "int_val_ival_v11",
    "fval_v11",
    "cvalue_offsetmap_v11",
    "model_lmap_v11",
)

SUBPATCH_ALLOWLIST: dict[str, tuple[str, ...]] = {
    "int_interval_v11": ("src/kernel/services/abstract_interp/int_interval.ml",),
    "int_val_ival_v11": (
        "src/kernel/services/abstract_interp/int_val.ml",
        "src/kernel/services/abstract_interp/ival.ml",
    ),
    "fval_v11": (
        "src/kernel/services/abstract_interp/float_interval.ml",
        "src/kernel/services/abstract_interp/fval.ml",
    ),
    "cvalue_offsetmap_v11": (
        "src/kernel/services/abstract_interp/offsetmap.ml",
        "src/kernel/services/abstract_interp/cvalue.ml",
    ),
    "model_lmap_v11": (
        "src/kernel/services/abstract_interp/locations.ml",
        "src/kernel/services/abstract_interp/lmap.ml",
        "src/kernel/services/abstract_interp/lmap_bitwise.ml",
    ),
}

ALLOWED_TARGET_FILES: frozenset[str] = frozenset(path for paths in SUBPATCH_ALLOWLIST.values() for path in paths)

TRACK2_EXTRACTED_CORES: tuple[tuple[str, str], ...] = (
    ("Ival_core_rocq", "ival-verified/rocq/extracted/ival_core_rocq"),
    ("Fval_core_rocq", "fval-verified/rocq/extracted/fval_core_rocq"),
    ("Offsetmap_core_rocq", "offsetmap-verified/rocq/extracted/offsetmap_core_rocq"),
    ("Cvalue_core_rocq", "cvalue-verified/rocq/extracted/cvalue_core_rocq"),
    ("Model_core_rocq", "model-verified/rocq/extracted/model_core_rocq"),
)

# Forbidden dummy-glue patterns on added lines inside patches/*.patch.
DUMMY_GLUE_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    (
        "ignored_core_call",
        re.compile(
            r"let\s+_\s*=\s*(?:Verified|CV|CV_ival|CV_v\.CV|C|OM_core|OM_vou|MC|MC_core|MC_loc\.MC)\.[a-zA-Z0-9_]+"
        ),
    ),
    (
        "ignore_core_call",
        re.compile(
            r"ignore\s*\(\s*(?:Verified|CV|CV_ival|CV_v\.CV|C|OM_core|OM_vou|MC|MC_core|MC_loc\.MC)\.[a-zA-Z0-9_]+"
        ),
    ),
    ("obj_magic", re.compile(r"\bObj\.magic\b")),
)


def parse_patch_targets(patch_path: pathlib.Path) -> list[str]:
    """Return sorted unique b/... paths modified by a unified diff patch."""
    targets: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            targets.add(line[len("+++ b/") :].strip())
    return sorted(targets)


def check_composition(repo_root: pathlib.Path) -> dict[str, Any]:
    """Audit Layer 16 sub-patch disjointness, allowlist, zero vendored files,
    zero dummy glue, and hygiene of the 5 Track 2 extracted cores."""
    layer_dir = repo_root / "dropin-integration" / "kernel_v11_patch"
    patches_dir = layer_dir / "patches"
    errors: list[str] = []

    # 1. Zero vendored extracted .ml/.mli or dune files under layer_dir
    vendored = [
        str(p.relative_to(layer_dir))
        for p in layer_dir.rglob("*")
        if p.is_file()
        and (
            p.name.endswith("_core_rocq.ml")
            or p.name.endswith("_core_rocq.mli")
            or p.name == "dune"
            or p.name == "dune-project"
        )
    ]
    if vendored:
        errors.append(f"vendored extracted/dune files found: {vendored}")

    # 2. Exact 5 sub-patches, exact allowlist, pairwise disjointness
    seen_files: dict[str, str] = {}
    subpatch_summary: dict[str, list[str]] = {}
    dummy_hits: list[str] = []

    for sub in SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.is_file():
            errors.append(f"missing patch: {p}")
            continue
        raw = p.read_bytes()
        if b"\r\n" in raw:
            errors.append(f"CRLF line endings in {p.name}")
        targets = parse_patch_targets(p)
        subpatch_summary[sub] = targets
        expected = sorted(SUBPATCH_ALLOWLIST[sub])
        if targets != expected:
            errors.append(f"{sub}.patch targets {targets} != expected {expected}")
        for t in targets:
            if t in seen_files:
                errors.append(f"overlap on {t}: {seen_files[t]} and {sub}")
            seen_files[t] = sub
        # Anti-dummy-glue check on added lines
        for lineno, line in enumerate(raw.decode("utf-8").splitlines(), start=1):
            if not line.startswith("+") or line.startswith("+++"):
                continue
            added = line[1:]
            for pname, pat in DUMMY_GLUE_PATTERNS:
                if pat.search(added):
                    dummy_hits.append(f"{sub}.patch:{lineno}:{pname}: {added.strip()}")

    if dummy_hits:
        errors.append(f"dummy-glue hits: {dummy_hits}")

    if set(seen_files.keys()) != ALLOWED_TARGET_FILES:
        errors.append(f"combined targets {sorted(seen_files)} != allowlist {sorted(ALLOWED_TARGET_FILES)}")

    # 3. Hygiene audit of the 5 Track 2 extracted cores in their stage directories
    core_audit: dict[str, dict[str, Any]] = {}
    for mod_name, rel_base in TRACK2_EXTRACTED_CORES:
        ml_path = repo_root / f"{rel_base}.ml"
        mli_path = repo_root / f"{rel_base}.mli"
        if not ml_path.is_file() or not mli_path.is_file():
            errors.append(f"missing Track 2 extracted core: {rel_base}.ml(i)")
            continue
        ml_txt = ml_path.read_text(encoding="utf-8")
        obj_magic = len(re.findall(r"\bObj\.magic\b", ml_txt))
        assert_false = len(re.findall(r"\bassert\s+false\b", ml_txt))
        phys_eq = len(re.findall(r"[^=!<>]==[^=]", ml_txt))
        mut_ref = len(re.findall(r"\bref\s+", ml_txt))
        core_audit[mod_name] = {
            "ml": f"{rel_base}.ml",
            "mli": f"{rel_base}.mli",
            "obj_magic": obj_magic,
            "assert_false": assert_false,
            "phys_eq": phys_eq,
            "mutable_ref": mut_ref,
        }
        if obj_magic or assert_false or phys_eq or mut_ref:
            errors.append(f"extraction hygiene violation in {mod_name}: {core_audit[mod_name]}")

    return {
        "ok": len(errors) == 0,
        "errors": errors,
        "subpatches": subpatch_summary,
        "target_file_count": len(seen_files),
        "vendored_count": len(vendored),
        "dummy_glue_count": len(dummy_hits),
        "core_audit": core_audit,
    }


def run_replay(label: str, repro_dir: pathlib.Path, out_path: pathlib.Path) -> dict[str, Any]:
    """Compile and execute probe_kernel_v11.ml plus the paired C99 Eva tests."""
    repro_dir = repro_dir.resolve()
    probe_ml = repro_dir / "probe_kernel_v11.ml"
    probe_cmxs = pathlib.Path(f"/tmp/probe_kernel_v11_{label}.cmxs")
    ctrl_c = repro_dir / "control_440_exact_int_to_float.c"

    compile_proc = subprocess.run(
        [
            "ocamlfind",
            "ocamlopt",
            "-shared",
            "-package",
            "frama-c.kernel,frama-c.kernel_base",
            "-o",
            str(probe_cmxs),
            str(probe_ml),
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    probe_runs: list[dict[str, Any]] = []
    probe_rc = compile_proc.returncode
    probe_stdout = compile_proc.stdout
    probe_stderr = compile_proc.stderr
    if compile_proc.returncode == 0:
        run_proc = subprocess.run(
            ["frama-c", str(ctrl_c), "-load-module", str(probe_cmxs)],
            capture_output=True,
            text=True,
            check=False,
        )
        probe_rc = run_proc.returncode
        probe_stdout = run_proc.stdout
        probe_stderr = run_proc.stderr
        for line in probe_stdout.splitlines():
            if line.startswith(("PASS: ", "FAIL: ")):
                status = line.startswith("PASS: ")
                rest = line[6:]
                name = rest.split(" (", 1)[0].strip()
                probe_runs.append({"name": name, "passed": status, "line": line})

    c_tests = [
        "defect_440_double_rounding.c",
        "control_440_exact_int_to_float.c",
        "defect_443_oob_paste.c",
        "control_443_inbounds_paste.c",
        "precision_trap8_and_residual7.c",
    ]
    c_results: dict[str, dict[str, Any]] = {}
    for fname in c_tests:
        proc = subprocess.run(
            ["frama-c", "-eva", str(repro_dir / fname)],
            capture_output=True,
            text=True,
            check=False,
        )
        c_results[fname] = {
            "returncode": proc.returncode,
            "stdout": proc.stdout,
            "stderr": proc.stderr,
        }

    result = {
        "label": label,
        "probe_compile_rc": compile_proc.returncode,
        "probe_rc": probe_rc,
        "probe_passed": sum(1 for r in probe_runs if r["passed"]),
        "probe_failed": sum(1 for r in probe_runs if not r["passed"]),
        "probes": probe_runs,
        "probe_stderr": probe_stderr,
        "c_reproducers": c_results,
    }
    out_path.write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
    return result


def compare_ptests(l15_tgz: pathlib.Path, l16_tgz: pathlib.Path) -> dict[str, Any]:
    """Compare two ptests result archives test-by-test."""

    def load(p: pathlib.Path) -> dict[str, str]:
        out: dict[str, str] = {}
        with tarfile.open(p, "r:gz") as tf:
            for m in tf.getmembers():
                if not m.isfile() or "result_bitwise" in m.name:
                    continue
                if m.name.endswith((".res.log", ".err.log")):
                    f = tf.extractfile(m)
                    if f is not None:
                        out[m.name] = f.read().decode("utf-8", errors="replace")
        return out

    d1, d2 = load(l15_tgz), load(l16_tgz)
    common = sorted(set(d1) & set(d2))
    diffs = [k for k in common if d1[k] != d2[k]]
    crashes = [
        k
        for k in common
        if ("Fatal error" in d2[k] or "Uncaught exception" in d2[k])
        and not ("Fatal error" in d1[k] or "Uncaught exception" in d1[k])
    ]
    return {
        "l15_logs": len(d1),
        "l16_logs": len(d2),
        "diffs": diffs,
        "new_crashes": crashes,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_comp = sub.add_parser("check-composition")
    p_comp.add_argument("--repo", type=pathlib.Path, default=pathlib.Path("."))

    p_rep = sub.add_parser("replay")
    p_rep.add_argument("--label", required=True)
    p_rep.add_argument("--repro-dir", type=pathlib.Path, required=True)
    p_rep.add_argument("--out", type=pathlib.Path, required=True)

    p_diff = sub.add_parser("diff-ptests")
    p_diff.add_argument("--l15", type=pathlib.Path, required=True)
    p_diff.add_argument("--l16", type=pathlib.Path, required=True)

    args = parser.parse_args(argv)
    if args.cmd == "check-composition":
        res = check_composition(args.repo.resolve())
        print(json.dumps(res, indent=2))
        return 0 if res["ok"] else 1
    if args.cmd == "replay":
        res = run_replay(args.label, args.repro_dir, args.out)
        print(
            json.dumps(
                {
                    "label": res["label"],
                    "probe_passed": res["probe_passed"],
                    "probe_failed": res["probe_failed"],
                }
            )
        )
        return 0
    if args.cmd == "diff-ptests":
        res = compare_ptests(args.l15, args.l16)
        print(json.dumps(res, indent=2))
        return 0 if not res["new_crashes"] else 1
    return 1


if __name__ == "__main__":
    sys.exit(main())
