#!/usr/bin/env python3
"""Standalone manifest integrity and OCaml extraction hygiene audit.

Runs in CI and locally with stdlib Python 3 only (no Frama-C-Verification
checkout required):
  1. Verifies every file in verified/VERIFIED_MANIFEST.json exists and matches
     its recorded SHA-256 checksum.
  2. Verifies every extracted Rocq OCaml core satisfies extraction hygiene:
     zero Obj.magic, zero assert false, zero physical equality (==), and
     zero mutable references (ref / :=).
  3. Verifies all patched upstream files exist and are disjoint across layers.
  4. Verifies every patched upstream file has the SHA-256 that
     sync_from_verification.py recorded for it after rebuilding it from
     upstream_base_commit and the drop-in layer patches, and that no layer
     patch failed to apply to that base.
  5. Verifies LF line endings across all fork-added files.

With --reassess-merge-json and --verification-repo (passed only by the
upstream re-assessment workflow, on a tree where reassess_upstream.py prepare
merged an upstream target cleanly), step 4 treats the patched files that
upstream changed between the base and the target apart: each must equal the
target with the layer patches applied, rebuilt from the layer patches of
Frama-C-Verification at the manifest's source_commit. A patched file whose
layer patch does not apply to the target, or whose layer changes the target
already carries, is listed as a section to rebase before the fork's upstream
base advances; the audit still exits 1, and reassess_upstream.py report gives
such a run the verdict PATCH_REBASE_NEEDED, which does not fail the workflow
when nothing else failed. Every other patched file is checked against its
recorded SHA-256, as without these options.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
import tempfile
from pathlib import Path
from typing import Any

FORK_ROOT = Path(__file__).resolve().parents[2]
MANIFEST_PATH = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"

FORBIDDEN_EXTRACTED_PATTERNS = [
    ("Obj.magic", re.compile(r"\bObj\.magic\b")),
    ("assert false", re.compile(r"\bassert\s+false\b")),
    ("physical equality (==)", re.compile(r"(?<![=!<>])==(?!=)")),
    ("mutable ref", re.compile(r"\bref\b|:=|!(?=[A-Za-z_])")),
]


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def strip_ocaml_comments_and_strings(src: str) -> str:
    """Strip OCaml (* ... *) comments (nested) and string literals before scanning."""
    out: list[str] = []
    i = 0
    n = len(src)
    depth = 0
    in_str = False
    while i < n:
        if depth > 0:
            if src[i : i + 2] == "(*":
                depth += 1
                i += 2
            elif src[i : i + 2] == "*)":
                depth -= 1
                i += 2
            else:
                if src[i] == "\n":
                    out.append("\n")
                i += 1
        elif in_str:
            if src[i] == "\\" and i + 1 < n:
                i += 2
            elif src[i] == '"':
                in_str = False
                i += 1
            else:
                i += 1
        else:
            if src[i : i + 2] == "(*":
                depth = 1
                i += 2
            elif src[i] == '"':
                in_str = True
                i += 1
            else:
                out.append(src[i])
                i += 1
    return "".join(out)


def check_against_target(
    manifest: dict[str, Any],
    expected: dict[str, str],
    target: str,
    touched: list[str],
    verification_repo: Path,
) -> tuple[int, list[str], list[str]]:
    """Compare each patched file upstream changed with the target plus the layer patches.

    The layer patches are read from Frama-C-Verification at the manifest's
    source_commit, and every patched upstream file is rebuilt from the target
    commit, in sync_from_verification.py's layer order. Returns the number of
    touched files equal to their rebuild, the errors, and the sections to rebase.
    """
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import sync_from_verification as sync

    errors: list[str] = []
    rebase: list[str] = []
    with tempfile.TemporaryDirectory(
        prefix="layer-patches-", ignore_cleanup_errors=True
    ) as tmp:
        patches_root = Path(tmp)
        sync.materialize_patches(verification_repo, manifest["source_commit"], patches_root)
        by_layer = sync.patched_files_by_layer(patches_root / "dropin-integration")
        paths = sorted({f for files in by_layer.values() for f in files})
        rebuilt, failures = sync.rebuild_patched_files(patches_root, target, paths)
    layers: dict[str, list[str]] = {}
    for layer, files in by_layer.items():
        for rel in files:
            layers.setdefault(rel, []).append(layer)
    target_blobs = sync.read_blobs(FORK_ROOT, target, touched)
    short = target[:10]
    equal = 0
    for rel in touched:
        via = ", ".join(layers.get(rel, [])) or "no layer patch"
        merged_file = FORK_ROOT / rel
        merged = merged_file.read_bytes() if merged_file.is_file() else None
        target_lf = (
            target_blobs[rel].replace(b"\r\n", b"\n") if rel in target_blobs else None
        )
        if rel in rebuilt:
            if merged == rebuilt[rel]:
                equal += 1
            else:
                errors.append(
                    f"Patched upstream file differs from upstream target {short} with its "
                    f"layer patches applied: {rel} (layers: {via})"
                )
        elif (
            target_lf is not None
            and hashlib.sha256(target_lf).hexdigest() == expected.get(rel)
        ):
            if merged == target_lf:
                rebase.append(
                    f"Upstream target {short} already carries the layer changes to {rel}: "
                    f"drop them from the layer patches before the fork's upstream base "
                    f"advances (layers: {via})"
                )
            else:
                errors.append(
                    f"Upstream target {short} carries the layer changes to {rel}, but the "
                    f"trial-merged file differs from the target's (layers: {via})"
                )
        else:
            reason = failures.get(rel, "not rebuilt")
            rebase.append(
                f"A layer patch does not apply to upstream target {short}: {rel} "
                f"({reason}); rebase it before the fork's upstream base advances "
                f"(layers: {via})"
            )
    return equal, errors, rebase


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument(
        "--reassess-merge-json",
        type=Path,
        help="reassess_upstream.py prepare output for the trial-merged tree being audited",
    )
    parser.add_argument(
        "--verification-repo",
        type=Path,
        help="a Frama-C-Verification git repository holding the manifest's source_commit",
    )
    parser.add_argument(
        "--json-out", type=Path, help="also write the result, error by error, to this file"
    )
    args = parser.parse_args()
    if (args.reassess_merge_json is None) != (args.verification_repo is None):
        parser.error("--reassess-merge-json and --verification-repo go together")

    errors: list[str] = []
    rebase: list[str] = []
    if not MANIFEST_PATH.is_file():
        print(f"FAIL: missing manifest {MANIFEST_PATH}", file=sys.stderr)
        return 1

    manifest = json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))
    files = manifest.get("files", [])
    if not files:
        errors.append("Manifest contains no files.")

    # 1. Verify SHA-256 and LF line endings for every tracked file
    extracted_count = 0
    for entry in files:
        rel = entry["path"]
        p = FORK_ROOT / rel
        if not p.is_file():
            errors.append(f"Missing tracked file: {rel}")
            continue
        actual = sha256_file(p)
        if actual != entry["sha256"]:
            errors.append(
                f"SHA-256 mismatch for {rel}: expected {entry['sha256']}, got {actual}"
            )
        raw = p.read_bytes()
        if b"\r\n" in raw:
            errors.append(f"CRLF line endings detected in {rel}")

        # 2. Hygiene checks on extracted Rocq OCaml cores
        if entry.get("kind") == "extracted_core":
            extracted_count += 1
            cleaned = strip_ocaml_comments_and_strings(raw.decode("utf-8"))
            for label, rx in FORBIDDEN_EXTRACTED_PATTERNS:
                m = rx.search(cleaned)
                if m:
                    line_no = cleaned[: m.start()].count("\n") + 1
                    errors.append(
                        f"Hygiene violation ({label}) in {rel}:{line_no}: {m.group(0)!r}"
                    )

    # 3. Verify patched upstream files exist and obey layer isolation rules:
    #    - kernel has zero overlap with any other layer
    #    - engine has zero overlap with any other layer except the explicit
    #      additive eva_ext and eva_v7 compositions on plugins/eva/src/
    #    - v4_*, v5_*, v6_*, eva_ext_*, and eva_v7_* sub-patches are strictly
    #      pairwise disjoint within each layer
    #    - only intentional clean layering across non_eva / v4 / v5 / hptmap_kernel / v6 / eva_ext / eva_v7
    patched = manifest.get("patched_upstream_files", {})
    all_patched: set[str] = set()
    v4_seen: dict[str, str] = {}
    v5_seen: dict[str, str] = {}
    v6_seen: dict[str, str] = {}
    eva_ext_seen: dict[str, str] = {}
    eva_v7_seen: dict[str, str] = {}
    v8_seen: dict[str, str] = {}
    v9_seen: dict[str, str] = {}
    v10_seen: dict[str, str] = {}
    v10b_seen: dict[str, str] = {}
    v11_seen: dict[str, str] = {}
    v12_seen: dict[str, str] = {}
    v13_seen: dict[str, str] = {}
    v14_seen: dict[str, str] = {}
    v15_seen: dict[str, str] = {}
    v16_seen: dict[str, str] = {}
    v17_seen: dict[str, str] = {}
    v19_seen: dict[str, str] = {}
    v21_seen: dict[str, str] = {}
    v22_seen: dict[str, str] = {}
    v23_seen: dict[str, str] = {}
    strict_seen: dict[str, str] = {}
    engine_eva_ext_allowed = {
        "plugins/eva/src/dune",
        "plugins/eva/src/partitioning/trace_partitioning.ml",
    }
    engine_eva_v7_allowed = {
        "plugins/eva/src/dune",
        "plugins/eva/src/domains/taint_domain.ml",
        "plugins/eva/src/engine/mem_exec.ml",
    }
    kernel_v9b_allowed = {
        "src/kernel/services/abstract_interp/base.ml",
    }
    engine_v9b_allowed = {
        "plugins/eva/src/partitioning/partition.ml",
        "plugins/eva/src/partitioning/trace_partitioning.ml",
    }
    engine_v10_allowed = {
        "plugins/eva/src/dune",
    }
    engine_v10b_allowed = {
        "plugins/eva/src/utils/engine_taint_hooks.ml",
    }
    kernel_v11_allowed = {
        "src/kernel/services/abstract_interp/int_interval.ml",
        "src/kernel/services/abstract_interp/int_val.ml",
        "src/kernel/services/abstract_interp/ival.ml",
        "src/kernel/services/abstract_interp/float_interval.ml",
        "src/kernel/services/abstract_interp/fval.ml",
        "src/kernel/services/abstract_interp/offsetmap.ml",
        "src/kernel/services/abstract_interp/cvalue.ml",
        "src/kernel/services/abstract_interp/locations.ml",
        "src/kernel/services/abstract_interp/lmap.ml",
        "src/kernel/services/abstract_interp/lmap_bitwise.ml",
    }
    kernel_v13_allowed = {
        "src/kernel/services/abstract_interp/int_interval.ml",
        "src/kernel/services/abstract_interp/int_val.ml",
        "src/kernel/services/abstract_interp/ival.ml",
        "src/kernel/services/abstract_interp/float_interval.ml",
        "src/kernel/services/abstract_interp/fval.ml",
        "src/kernel/services/abstract_interp/offsetmap.ml",
        "src/kernel/services/abstract_interp/cvalue.ml",
        "src/kernel/services/abstract_interp/lmap.ml",
        "src/kernel/services/abstract_interp/lmap_bitwise.ml",
    }
    engine_v13_allowed = {
        "plugins/eva/src/values/cvalue_forward.ml",
        "plugins/eva/src/values/cvalue_backward.ml",
        "plugins/eva/src/domains/cvalue/builtins_watchpoint.ml",
    }
    engine_v14_allowed = {
        "plugins/eva/src/utils/engine_taint_hooks.ml",
    }
    engine_v16_allowed = {
        "plugins/eva/src/partitioning/trace_partitioning.ml",
    }
    kernel_v17_allowed = {
        "src/kernel/services/abstract_interp/ival.ml",
    }
    engine_v19_allowed = {
        "plugins/eva/src/partitioning/trace_partitioning.ml",
    }
    kernel_v21_allowed = {
        "src/kernel/services/abstract_interp/base.ml",
        "src/kernel/services/abstract_interp/cvalue.ml",
        "src/kernel/services/abstract_interp/int_interval.ml",
    }
    kernel_v22_allowed = {
        "src/kernel/services/abstract_interp/cvalue.ml",
        "src/kernel/services/abstract_interp/float_interval.ml",
        "src/kernel/services/abstract_interp/int_interval.ml",
        "src/kernel/services/abstract_interp/int_val.ml",
        "src/kernel/services/abstract_interp/ival.ml",
        "src/kernel/services/abstract_interp/lmap.ml",
        "src/kernel/services/abstract_interp/lmap_bitwise.ml",
        "src/kernel/services/abstract_interp/locations.ml",
        "src/kernel/services/abstract_interp/offsetmap.ml",
    }
    kernel_v23_allowed = {
        "src/kernel/services/abstract_interp/cvalue.ml",
    }
    for layer, plist in patched.items():
        for rel in plist:
            all_patched.add(rel)
            if not (FORK_ROOT / rel).is_file():
                errors.append(f"Patched upstream file missing ({layer}): {rel}")
            if layer in ("kernel", "engine"):
                if rel in strict_seen:
                    errors.append(
                        f"Overlapping patched file across {strict_seen[rel]} and {layer}: {rel}"
                    )
                strict_seen[rel] = layer
            elif layer.startswith("v4_"):
                if rel in v4_seen:
                    errors.append(
                        f"Overlapping v4 sub-patch file across {v4_seen[rel]} and {layer}: {rel}"
                    )
                v4_seen[rel] = layer
            elif layer.startswith("v5_"):
                if rel in v5_seen:
                    errors.append(
                        f"Overlapping v5 sub-patch file across {v5_seen[rel]} and {layer}: {rel}"
                    )
                v5_seen[rel] = layer
            elif layer.startswith("v6_"):
                if rel in v6_seen:
                    errors.append(
                        f"Overlapping v6 sub-patch file across {v6_seen[rel]} and {layer}: {rel}"
                    )
                v6_seen[rel] = layer
            elif layer.startswith("eva_ext_"):
                if rel in eva_ext_seen:
                    errors.append(
                        f"Overlapping eva_ext sub-patch file across {eva_ext_seen[rel]} and {layer}: {rel}"
                    )
                eva_ext_seen[rel] = layer
            elif layer.startswith("eva_v7_"):
                if rel in eva_v7_seen:
                    errors.append(
                        f"Overlapping eva_v7 sub-patch file across {eva_v7_seen[rel]} and {layer}: {rel}"
                    )
                eva_v7_seen[rel] = layer
            elif layer.startswith("v8a_") or layer.startswith("v8b_"):
                if rel in v8_seen:
                    errors.append(
                        f"Overlapping v8 sub-patch file across {v8_seen[rel]} and {layer}: {rel}"
                    )
                v8_seen[rel] = layer
            elif layer.startswith("v9a_") or layer.startswith("v9b_"):
                if rel in v9_seen:
                    errors.append(
                        f"Overlapping v9 sub-patch file across {v9_seen[rel]} and {layer}: {rel}"
                    )
                v9_seen[rel] = layer
            elif layer.startswith("v10_"):
                if rel in v10_seen:
                    errors.append(
                        f"Overlapping v10 sub-patch file across {v10_seen[rel]} and {layer}: {rel}"
                    )
                v10_seen[rel] = layer
            elif layer.startswith("v10b_"):
                if rel in v10b_seen:
                    errors.append(
                        f"Overlapping v10b sub-patch file across {v10b_seen[rel]} and {layer}: {rel}"
                    )
                v10b_seen[rel] = layer
            elif layer.startswith("v11_"):
                if rel in v11_seen:
                    errors.append(
                        f"Overlapping v11 sub-patch file across {v11_seen[rel]} and {layer}: {rel}"
                    )
                v11_seen[rel] = layer
            elif layer.startswith("v12_"):
                if rel in v12_seen:
                    errors.append(
                        f"Overlapping v12 sub-patch file across {v12_seen[rel]} and {layer}: {rel}"
                    )
                v12_seen[rel] = layer
            elif layer.startswith("v13_"):
                if rel in v13_seen:
                    errors.append(
                        f"Overlapping v13 sub-patch file across {v13_seen[rel]} and {layer}: {rel}"
                    )
                v13_seen[rel] = layer
            elif layer.startswith("v14_"):
                if rel in v14_seen:
                    errors.append(
                        f"Overlapping v14 sub-patch file across {v14_seen[rel]} and {layer}: {rel}"
                    )
                v14_seen[rel] = layer
            elif layer.startswith("v15_"):
                if rel in v15_seen:
                    errors.append(
                        f"Overlapping v15 sub-patch file across {v15_seen[rel]} and {layer}: {rel}"
                    )
                v15_seen[rel] = layer
            elif layer.startswith("v16_"):
                if rel in v16_seen:
                    errors.append(
                        f"Overlapping v16 sub-patch file across {v16_seen[rel]} and {layer}: {rel}"
                    )
                v16_seen[rel] = layer
            elif layer.startswith("v17_"):
                if rel in v17_seen:
                    errors.append(
                        f"Overlapping v17 sub-patch file across {v17_seen[rel]} and {layer}: {rel}"
                    )
                v17_seen[rel] = layer
            elif layer.startswith("v19_"):
                if rel in v19_seen:
                    errors.append(
                        f"Overlapping v19 sub-patch file across {v19_seen[rel]} and {layer}: {rel}"
                    )
                v19_seen[rel] = layer
            elif layer.startswith("v21_"):
                if rel in v21_seen:
                    errors.append(
                        f"Overlapping v21 sub-patch file across {v21_seen[rel]} and {layer}: {rel}"
                    )
                v21_seen[rel] = layer
            elif layer.startswith("v22_"):
                if rel in v22_seen:
                    errors.append(
                        f"Overlapping v22 sub-patch file across {v22_seen[rel]} and {layer}: {rel}"
                    )
                v22_seen[rel] = layer
            elif layer.startswith("v23_"):
                if rel in v23_seen:
                    errors.append(
                        f"Overlapping v23 sub-patch file across {v23_seen[rel]} and {layer}: {rel}"
                    )
                v23_seen[rel] = layer
    for layer, plist in patched.items():
        if layer not in ("kernel", "engine"):
            for rel in plist:
                if rel in strict_seen:
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("eva_ext_")
                        and rel in engine_eva_ext_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("eva_v7_")
                        and rel in engine_eva_v7_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v9b_")
                        and rel in kernel_v9b_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v9b_")
                        and rel in engine_v9b_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v10_")
                        and rel in engine_v10_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v10b_")
                        and rel in engine_v10b_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v11_")
                        and rel in kernel_v11_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v13_")
                        and rel in kernel_v13_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v13_")
                        and rel in engine_v13_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v14_")
                        and rel in engine_v14_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v16_")
                        and rel in engine_v16_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v17_")
                        and rel in kernel_v17_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "engine"
                        and layer.startswith("v19_")
                        and rel in engine_v19_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v21_")
                        and rel in kernel_v21_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v22_")
                        and rel in kernel_v22_allowed
                    ):
                        continue
                    if (
                        strict_seen[rel] == "kernel"
                        and layer.startswith("v23_")
                        and rel in kernel_v23_allowed
                    ):
                        continue
                    errors.append(
                        f"Overlapping patched file across {strict_seen[rel]} and {layer}: {rel}"
                    )

    # 4. Verify each patched upstream file is the upstream base with its layer
    #    patches applied, as rebuilt and hashed by sync_from_verification.py.
    #    The fork file is hashed as it is, with no line-ending conversion.
    #    In a re-assessment, the files upstream changed between the base and
    #    the target are compared with the target plus the layer patches instead.
    expected = manifest.get("patched_upstream_sha256")
    not_applied = manifest.get("patched_upstream_not_applied", {})
    base = str(manifest.get("upstream_base_commit", ""))[:10]
    rebuilt_ok = 0
    target = ""
    touched: list[str] = []
    target_ok = 0
    if args.reassess_merge_json is not None:
        merge = json.loads(args.reassess_merge_json.read_text(encoding="utf-8"))
        if merge.get("merge_status") == "clean":
            target = str(merge["target_sha"])
            touched = sorted(set(merge.get("touched_patched_files", [])) & all_patched)
    if expected is None:
        errors.append(
            "Manifest records no patched_upstream_sha256: rerun sync_from_verification.py"
        )
    else:
        if touched:
            target_ok, target_errors, rebase = check_against_target(
                manifest, expected, target, touched, args.verification_repo
            )
            errors.extend(target_errors)
        for rel in sorted(all_patched):
            if rel in touched:
                continue
            p = FORK_ROOT / rel
            if rel in not_applied:
                errors.append(
                    f"Layer patch does not apply to upstream base {base}: {rel} "
                    f"({not_applied[rel]})"
                )
            elif rel not in expected:
                errors.append(f"No rebuilt SHA-256 recorded for patched upstream file: {rel}")
            elif p.is_file() and sha256_file(p) != expected[rel]:
                errors.append(
                    f"Patched upstream file differs from upstream base {base} with its "
                    f"layer patches applied: {rel}"
                )
            elif p.is_file():
                rebuilt_ok += 1

    # 5. Verify LF endings on all fork-added scripts, workflows, and dune files
    extra_dirs = [
        FORK_ROOT / "verified" / "scripts",
        FORK_ROOT / "verified" / "docker",
        FORK_ROOT / "src" / "verified_cores",
        FORK_ROOT / "src" / "verified_engine_cores",
        FORK_ROOT / "src" / "verified_non_eva_cores",
        FORK_ROOT / "src" / "verified_v4_cores",
        FORK_ROOT / "src" / "verified_v5_cores",
        FORK_ROOT / "src" / "lib" / "utils" / "verified_hptmap_kernel",
        FORK_ROOT / "src" / "verified_v6_cores",
        FORK_ROOT / "src" / "verified_eva_ext_cores",
        FORK_ROOT / "src" / "verified_eva_v7_cores",
        FORK_ROOT / "src" / "verified_wp_gap_cores",
        FORK_ROOT / "src" / "verified_eva_gap_cores",
        FORK_ROOT / "src" / "verified_eva_v10_cores",
        FORK_ROOT / "verified" / "fc_certc",
        FORK_ROOT / "plugins" / "verified_eva_domains",
        FORK_ROOT / ".github" / "workflows",
    ]
    for d in extra_dirs:
        if not d.is_dir():
            continue
        for f in sorted(d.rglob("*")):
            if "__pycache__" in f.parts or f.suffix == ".pyc":
                continue
            if f.is_file() and b"\r\n" in f.read_bytes():
                errors.append(
                    f"CRLF line endings in {f.relative_to(FORK_ROOT).as_posix()}"
                )

    def write_json(passed: bool, summary: str) -> None:
        if args.json_out is None:
            return
        result = {
            "passed": passed,
            "summary": summary,
            "errors": errors,
            "rebase_needed": rebase,
            "upstream_target": target or None,
            "touched_patched_files": touched,
            "touched_equal_to_target_rebuild": target_ok,
        }
        args.json_out.write_text(
            json.dumps(result, indent=2) + "\n", encoding="utf-8", newline="\n"
        )

    if errors or rebase:
        header = f"AUDIT FAILED ({len(errors)} error(s)"
        if touched:
            header += (
                f", {len(rebase)} layer patch section(s) to rebase onto upstream "
                f"target {target[:10]}"
            )
        header += ")"
        print(f"{header}:", file=sys.stderr)
        for e in errors:
            print(f"  - {e}", file=sys.stderr)
        for r in rebase:
            print(f"  - Rebase needed: {r}", file=sys.stderr)
        write_json(False, header)
        return 1

    target_note = (
        f"; {target_ok} changed upstream and equal to their layer patches applied to "
        f"upstream target {target[:10]}"
        if touched
        else ""
    )
    summary = (
        f"AUDIT PASSED: {manifest['core_count']} verified cores "
        f"({extracted_count} extracted OCaml files clean), "
        f"{len(files)} SHA-256 checksums verified, "
        f"{len(all_patched)} patched upstream files "
        f"({rebuilt_ok} equal to their layer patches applied to upstream base {base}"
        f"{target_note}), "
        f"0 hygiene or CRLF issues."
    )
    print(summary)
    write_json(True, summary)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
