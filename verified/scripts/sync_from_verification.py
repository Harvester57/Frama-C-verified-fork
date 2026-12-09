#!/usr/bin/env python3
"""Deterministic one-way sync from Frama-C-Verification into Frama-C-verified-fork.

Copies Rocq-extracted OCaml cores, audited shims, Eva domain adapters (with the
engine taint overlay applied), and self-contained regression suites from a local
checkout of Frama-C-Verification, writes Dune build files for the built-in
verified Eva domains plugin, normalizes text files to LF, and regenerates
verified/VERIFIED_MANIFEST.json.

Usage:
    python3 verified/scripts/sync_from_verification.py \
        --verification-repo ../Frama-C-Verification [--apply-patches]
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Any

FORK_ROOT = Path(__file__).resolve().parents[2]

KERNEL_CORES = [
    ("ival-verified", "ival_core_rocq", "Ival_core"),
    ("fval-verified", "fval_core_rocq", "Fval_core"),
    ("builtins-float-verified", "builtins_float_core_rocq", "BuiltinsFloat_core"),
    ("cvalue-verified", "cvalue_core_rocq", "Cvalue_core"),
    ("offsetmap-verified", "offsetmap_core_rocq", "Offsetmap_core"),
    ("model-verified", "model_core_rocq", "Model_core"),
]

ENGINE_CORES = [
    ("taint-verified", "taint_core_rocq", "Taint_core"),
]

NON_EVA_CORES = [
    ("rte-verified", "rte_core_rocq", "Rte_core"),
    ("acsl-typing-verified", "acsl_typing_core_rocq", "AcslTyping_core"),
    ("cil-verified", "cil_core_rocq", "Cil_core"),
    ("cil-transform-verified", "cil_transform_core_rocq", "CilTransform_core"),
    ("wp-qed-verified", "wp_qed_core_rocq", "WpQed_core"),
    ("wp-vc-verified", "wp_vc_core_rocq", "WpVc_core"),
    ("wp-region-why3-verified", "wp_region_why3_core_rocq", "WpRegionWhy3_core"),
]

V4_CORES = [
    ("parser-verified", "parser_core_rocq", "Parser_core"),
    ("kernel-spec-verified", "kernel_spec_core_rocq", "KernelSpec_core"),
    ("wp-backend-verified", "wp_backend_core_rocq", "WpBackend_core"),
    ("from-pdg-slicing-verified", "from_pdg_slicing_core_rocq", "FromPdgSlicing_core"),
]

V4_SUBPATCHES = ("lib_reexport", "parser", "kernelspec", "wpbackend", "fps")

V5_CORES = [
    ("eacsl-verified", "eacsl_core_rocq", "Eacsl_core"),
    ("eacsl-ext-verified", "eacsl_ext_core_rocq", "EacslExt_core"),
    ("specialized-plugins-verified", "specialized_plugins_core_rocq", "SpecializedPlugins_core"),
]

V5_SUBPATCHES = (
    "lib_reexport",
    "eacsl_ocaml",
    "eacsl_runtime",
    "specialized_aorai_inst_imp",
    "specialized_analysis",
)

EVA_DOMAIN_CORES = [
    ("inout-sign-verified", "inout_sign_core_rocq", "InoutSign_core"),
    ("equality-verified", "equality_core_rocq", "Equality_core"),
    ("symbolic-locs-verified", "symbolic_locs_core_rocq", "SymbolicLocs_core"),
    ("octagons-verified", "octagons_core_rocq", "Octagons_core"),
    ("gauges-verified", "gauges_core_rocq", "Gauges_core"),
    ("bitwise-offsm-verified", "bitwise_offsm_rocq", "BitwiseOffsm_core"),
    ("multidim-glue-verified", "multidim_glue_rocq", "MultidimGlue_core"),
]

EVA_ADAPTERS = [
    ("verified_sign", "verified-sign"),
    ("verified_equality", "verified-equality"),
    ("verified_taint", "verified-taint"),
    ("verified_symbolic_locs", "verified-symbolic-locs"),
    ("verified_octagon", "verified-octagon"),
    ("verified_gauges", "verified-gauges"),
    ("verified_bitwise", "verified-bitwise"),
    ("verified_multidim", "verified-multidim"),
]

ENGINE_PTESTS_CLASSIFICATION = {
    "plugins/eva/tests/secure_flow/malloc3.0": {
        "category": "soundness_fix",
        "reason": "Taint_core #48 engine hook fix: tainted control scope merges states soundly across allocation paths.",
    },
    "plugins/eva/tests/secure_flow/loop3.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/secure_flow/loop4.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/secure_flow/loop5.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
    "plugins/eva/tests/value/taint.0": {
        "category": "precision",
        "reason": "Taint_core #48 engine hook: trace partitioning merges states when closing a tainted control scope.",
    },
}

V5_CROSS_LAYER_PTESTS_CLASSIFICATION = {
    "tests/spec/statement_behavior.0": {
        "category": "soundness_fix",
        "reason": "SpecializedPlugins_core #363 (Inout api_inout_asm): inline asm inputs and outputs are now soundly recorded in operational inputs and sure outputs.",
    },
}

VERIFIED_EVA_DUNE_PROJECT = """\
(lang dune 3.15)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                        ;;
;;  SPDX-License-Identifier LGPL-2.1                                      ;;
;;  Copyright (C) Frama-C-Verification contributors                       ;;
;;                                                                        ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(name frama-c-verified-eva)
(using dune_site 0.1)
"""

VERIFIED_EVA_CORES_DUNE = """\
; Extracted, Rocq-verified Eva domain cores bundled into the built-in
; verified_eva_domains plugin. Reuses Zarith_shim and Float_shim (+ C stubs)
; from frama-c.verified_cores so float_shim_stubs.c is linked once.

(library
 (name frama_c_verified_eva_cores)
 (public_name frama-c-verified-eva.cores)
 (flags :standard -open Frama_c_verified_cores -w -a)
 (libraries frama-c.verified_cores zarith))
"""

VERIFIED_EVA_SRC_DUNE = """\
; Built-in Frama-C plugin registering all 8 Rocq-verified Eva domains
; (verified-sign, verified-equality, verified-taint, verified-symbolic-locs,
; verified-octagon, verified-gauges, verified-bitwise, verified-multidim)
; directly in Frama-C without requiring -load-module.

(env
 (_ (flags :standard -w -9-40-41-42-44-45-70)))

(library
 (name verified_eva_domains)
 (optional)
 (public_name frama-c-verified-eva.core)
 (flags
  -open Frama_c_kernel
  -open Frama_c_verified_eva_cores
  -open Frama_c_verified_engine_cores
  :standard)
 (libraries
  frama-c.kernel
  frama-c-eva.core
  frama-c-verified-eva.cores
  frama-c.verified_engine_cores
  zarith))

(plugin
 (optional)
 (name verified_eva_domains)
 (libraries frama-c-verified-eva.core)
 (site (frama-c plugins)))
"""

VERIFIED_EVA_INIT_ML = """\
(* Forces linking and registration of all 8 verified Eva domain adapters
   when the built-in verified_eva_domains plugin is loaded by Frama-C. *)

let () =
  ignore Verified_sign.registered;
  ignore Verified_equality.registered;
  ignore Verified_taint.registered;
  ignore Verified_symbolic_locs.registered;
  ignore Verified_octagon.registered;
  ignore Verified_gauges.registered;
  ignore Verified_bitwise.registered;
  ignore Verified_multidim.registered
"""


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def write_lf(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    normalized = content.replace("\r\n", "\n").replace("\r", "\n")
    path.write_bytes(normalized.encode("utf-8"))


def copy_lf(src: Path, dst: Path) -> None:
    dst.parent.mkdir(parents=True, exist_ok=True)
    data = src.read_bytes()
    try:
        text = data.decode("utf-8")
    except UnicodeDecodeError:
        dst.write_bytes(data)
        return
    normalized = text.replace("\r\n", "\n").replace("\r", "\n")
    dst.write_bytes(normalized.encode("utf-8"))


def copy_tree_lf(src: Path, dst: Path) -> None:
    if dst.exists():
        shutil.rmtree(dst)
    dst.mkdir(parents=True, exist_ok=True)
    for item in sorted(src.rglob("*")):
        rel = item.relative_to(src)
        target = dst / rel
        if item.is_dir():
            target.mkdir(parents=True, exist_ok=True)
        else:
            copy_lf(item, target)


def git_rev_parse(repo: Path, ref: str = "HEAD") -> str:
    proc = subprocess.run(
        ["git", "-C", str(repo), "rev-parse", ref],
        capture_output=True,
        text=True,
        check=True,
    )
    return proc.stdout.strip()


def extract_patch_files(patch_path: Path) -> list[str]:
    text = patch_path.read_text(encoding="utf-8")
    return sorted(set(re.findall(r"^diff --git a/(\S+) b/\S+$", text, flags=re.MULTILINE)))


def apply_taint_overlay(taint_ml: Path, overlay_patch: Path) -> None:
    """Apply the 9-line verified-taint-overlay.patch cleanly to verified_taint.ml."""
    patch_text = overlay_patch.read_text(encoding="utf-8").replace("\r\n", "\n")
    tmp_patch = taint_ml.parent / ".tmp_taint_overlay.patch"
    tmp_patch.write_bytes(patch_text.encode("utf-8"))
    try:
        subprocess.run(
            ["git", "apply", "--directory", str(taint_ml.parent.relative_to(FORK_ROOT)).replace("\\", "/"), str(tmp_patch)],
            cwd=FORK_ROOT,
            check=True,
            capture_output=True,
            text=True,
        )
    except subprocess.CalledProcessError as exc:
        raise RuntimeError(
            f"Failed to apply verified-taint-overlay.patch: {exc.stdout}\n{exc.stderr}"
        ) from exc
    finally:
        if tmp_patch.exists():
            tmp_patch.unlink()
    # Re-normalize to LF after git apply on Windows.
    copy_lf(taint_ml, taint_ml)


def apply_patch_list(patches: list[Path]) -> None:
    for p in patches:
        text = p.read_text(encoding="utf-8").replace("\r\n", "\n")
        tmp = FORK_ROOT / f".tmp_{p.name}"
        tmp.write_bytes(text.encode("utf-8"))
        try:
            subprocess.run(["git", "-C", str(FORK_ROOT), "apply", "--check", str(tmp)], check=True)
            subprocess.run(["git", "-C", str(FORK_ROOT), "apply", str(tmp)], check=True)
            print(f"[sync] applied {p.name}")
        finally:
            if tmp.exists():
                tmp.unlink()


def apply_upstream_patches(ver_root: Path) -> None:
    di = ver_root / "dropin-integration"
    patches = [
        di / "kernel_patch" / "verified-kernel.patch",
        di / "engine_patch" / "verified-engine.patch",
        di / "non_eva_patch" / "verified-non-eva.patch",
        *(di / "v4_patch" / "patches" / f"{sub}.patch" for sub in V4_SUBPATCHES),
        *(di / "v5_patch" / "patches" / f"{sub}.patch" for sub in V5_SUBPATCHES),
    ]
    apply_patch_list(patches)


def apply_v4_patches(ver_root: Path) -> None:
    di = ver_root / "dropin-integration"
    patches = [di / "v4_patch" / "patches" / f"{sub}.patch" for sub in V4_SUBPATCHES]
    apply_patch_list(patches)


def apply_v5_patches(ver_root: Path) -> None:
    di = ver_root / "dropin-integration"
    patches = [di / "v5_patch" / "patches" / f"{sub}.patch" for sub in V5_SUBPATCHES]
    apply_patch_list(patches)


def rel_posix(path: Path) -> str:
    return path.relative_to(FORK_ROOT).as_posix()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--verification-repo",
        type=Path,
        default=FORK_ROOT.parent / "Frama-C-Verification",
        help="Path to local Frama-C-Verification checkout.",
    )
    parser.add_argument(
        "--apply-patches",
        action="store_true",
        help="Also apply all v3 + v4 + v5 upstream wiring patches onto a clean upstream base.",
    )
    parser.add_argument(
        "--apply-v4-patches",
        action="store_true",
        help="Apply only the 5 v4_patch sub-patches onto an already v3-patched fork.",
    )
    parser.add_argument(
        "--apply-v5-patches",
        action="store_true",
        help="Apply only the 5 v5_patch sub-patches onto an already v4-patched fork.",
    )
    args = parser.parse_args()

    ver_root = args.verification_repo.resolve()
    di = ver_root / "dropin-integration"
    if not di.is_dir():
        print(f"ERROR: dropin-integration not found under {ver_root}", file=sys.stderr)
        return 2

    if args.apply_patches:
        apply_upstream_patches(ver_root)
    elif args.apply_v4_patches:
        apply_v4_patches(ver_root)
    elif args.apply_v5_patches:
        apply_v5_patches(ver_root)

    manifest_files: list[dict[str, Any]] = []
    manifest_cores: list[dict[str, Any]] = []

    def sync_core_group(
        cores: list[tuple[str, str, str]],
        dst_dir: Path,
        library: str,
        layer: str,
    ) -> None:
        dst_dir.mkdir(parents=True, exist_ok=True)
        for stage, mod, core_name in cores:
            entry_files: list[str] = []
            for ext in (".ml", ".mli"):
                src = ver_root / stage / "rocq" / "extracted" / f"{mod}{ext}"
                dst = dst_dir / f"{mod}{ext}"
                copy_lf(src, dst)
                rp = rel_posix(dst)
                entry_files.append(rp)
                manifest_files.append(
                    {
                        "path": rp,
                        "source": f"{stage}/rocq/extracted/{mod}{ext}",
                        "kind": "extracted_core",
                        "layer": layer,
                        "stage": stage,
                        "core": core_name,
                        "sha256": sha256_file(dst),
                    }
                )
            manifest_cores.append(
                {
                    "core": core_name,
                    "stage": stage,
                    "module": mod,
                    "layer": layer,
                    "library": library,
                    "files": entry_files,
                }
            )

    def sync_shim(src_rel: str, dst: Path, layer: str) -> None:
        src = ver_root / src_rel
        copy_lf(src, dst)
        manifest_files.append(
            {
                "path": rel_posix(dst),
                "source": src_rel,
                "kind": "audited_shim",
                "layer": layer,
                "sha256": sha256_file(dst),
            }
        )

    # 1. Kernel layer (src/verified_cores)
    k_dst = FORK_ROOT / "src" / "verified_cores"
    sync_core_group(KERNEL_CORES, k_dst, "frama-c.verified_cores", "kernel")
    sync_shim("fval-verified/rocq/zarith_shim.ml", k_dst / "zarith_shim.ml", "kernel")
    sync_shim("fval-verified/rocq/float_shim.ml", k_dst / "float_shim.ml", "kernel")
    sync_shim("fval-verified/rocq/float_shim_stubs.c", k_dst / "float_shim_stubs.c", "kernel")
    copy_lf(di / "kernel_patch" / "verified_cores.dune", k_dst / "dune")

    # 2. Engine layer (src/verified_engine_cores)
    e_dst = FORK_ROOT / "src" / "verified_engine_cores"
    sync_core_group(ENGINE_CORES, e_dst, "frama-c.verified_engine_cores", "engine")
    sync_shim("taint-verified/rocq/zarith_shim.ml", e_dst / "zarith_shim.ml", "engine")
    copy_lf(di / "engine_patch" / "verified_engine_cores.dune", e_dst / "dune")

    # 3. Non-Eva layer (src/verified_non_eva_cores)
    n_dst = FORK_ROOT / "src" / "verified_non_eva_cores"
    sync_core_group(NON_EVA_CORES, n_dst, "frama-c.verified_non_eva_cores", "non_eva")
    sync_shim("fval-verified/rocq/zarith_shim.ml", n_dst / "zarith_shim.ml", "non_eva")
    copy_lf(di / "non_eva_patch" / "verified_non_eva_cores.dune", n_dst / "dune")

    # 3b. Unified v4 subsystem layer (src/verified_v4_cores)
    v4_dst = FORK_ROOT / "src" / "verified_v4_cores"
    sync_core_group(V4_CORES, v4_dst, "frama-c.verified_v4_cores", "v4")
    sync_shim("fval-verified/rocq/zarith_shim.ml", v4_dst / "zarith_shim.ml", "v4")
    copy_lf(di / "v4_patch" / "verified_v4_cores.dune", v4_dst / "dune")

    # 3c. Unified v5 subsystem layer (src/verified_v5_cores)
    v5_dst = FORK_ROOT / "src" / "verified_v5_cores"
    sync_core_group(V5_CORES, v5_dst, "frama-c.verified_v5_cores", "v5")
    sync_shim("eacsl-verified/rocq/zarith_shim.ml", v5_dst / "zarith_shim.ml", "v5")
    copy_lf(di / "v5_patch" / "verified_v5_cores.dune", v5_dst / "dune")

    # 4. Built-in Verified Eva Domains plugin (plugins/verified_eva_domains)
    p_root = FORK_ROOT / "plugins" / "verified_eva_domains"
    p_cores = p_root / "cores"
    p_src = p_root / "src"
    write_lf(p_root / "dune-project", VERIFIED_EVA_DUNE_PROJECT)
    write_lf(p_root / "frama-c-verified-eva.opam", "")
    sync_core_group(EVA_DOMAIN_CORES, p_cores, "frama-c-verified-eva.cores", "eva_domains")
    write_lf(p_cores / "dune", VERIFIED_EVA_CORES_DUNE)

    p_src.mkdir(parents=True, exist_ok=True)
    for common_name in ("dropin_glue.ml", "dropin_bridge.ml"):
        common_src = di / "eva_plugins" / "common" / common_name
        common_dst = p_src / common_name
        copy_lf(common_src, common_dst)
        manifest_files.append(
            {
                "path": rel_posix(common_dst),
                "source": f"dropin-integration/eva_plugins/common/{common_name}",
                "kind": "adapter",
                "layer": "eva_domains",
                "sha256": sha256_file(common_dst),
            }
        )

    for adapter_dir, _domain_name in EVA_ADAPTERS:
        src = di / "eva_plugins" / adapter_dir / f"{adapter_dir}.ml"
        dst = p_src / f"{adapter_dir}.ml"
        copy_lf(src, dst)
        if adapter_dir == "verified_taint":
            apply_taint_overlay(dst, di / "engine_patch" / "verified-taint-overlay.patch")
        manifest_files.append(
            {
                "path": rel_posix(dst),
                "source": f"dropin-integration/eva_plugins/{adapter_dir}/{adapter_dir}.ml",
                "kind": "adapter",
                "layer": "eva_domains",
                "overlay_applied": adapter_dir == "verified_taint",
                "sha256": sha256_file(dst),
            }
        )

    init_dst = p_src / "verified_eva_domains_init.ml"
    write_lf(init_dst, VERIFIED_EVA_INIT_ML)
    write_lf(p_src / "dune", VERIFIED_EVA_SRC_DUNE)

    # 5. Self-contained regression test suites under verified/tests/
    tests_dst = FORK_ROOT / "verified" / "tests"
    copy_tree_lf(di / "kernel_patch" / "reproducers", tests_dst / "kernel")
    copy_tree_lf(di / "reproducers", tests_dst / "eva_domains")
    copy_tree_lf(di / "engine_patch" / "reproducers", tests_dst / "engine")
    copy_tree_lf(di / "non_eva_patch" / "reproducers", tests_dst / "non_eva")
    copy_tree_lf(di / "v4_patch" / "reproducers", tests_dst / "v4")
    copy_tree_lf(di / "v5_patch" / "reproducers", tests_dst / "v5")

    # Merge ptests classifications from all layers into verified/tests/ptests_classification.json
    merged_cls: dict[str, Any] = {}
    for cls_path in (
        di / "kernel_patch" / "ptests_classification.json",
        di / "non_eva_patch" / "ptests_classification.json",
        di / "unified_patch" / "ptests_classification.json",
        di / "v4_patch" / "ptests_classification.json",
        di / "v5_patch" / "ptests_classification.json",
    ):
        if cls_path.exists():
            merged_cls.update(json.loads(cls_path.read_text(encoding="utf-8")))
    merged_cls.update(ENGINE_PTESTS_CLASSIFICATION)
    merged_cls.update(V5_CROSS_LAYER_PTESTS_CLASSIFICATION)
    write_lf(
        tests_dst / "ptests_classification.json",
        json.dumps(dict(sorted(merged_cls.items())), indent=2) + "\n",
    )

    # 6. Record exact patched upstream file inventory from all v3 + v4 + v5 patches
    patched_by_layer: dict[str, list[str]] = {
        "kernel": extract_patch_files(di / "kernel_patch" / "verified-kernel.patch"),
        "engine": extract_patch_files(di / "engine_patch" / "verified-engine.patch"),
        "non_eva": extract_patch_files(di / "non_eva_patch" / "verified-non-eva.patch"),
    }
    for sub in V4_SUBPATCHES:
        patched_by_layer[f"v4_{sub}"] = extract_patch_files(
            di / "v4_patch" / "patches" / f"{sub}.patch"
        )
    for sub in V5_SUBPATCHES:
        patched_by_layer[f"v5_{sub}"] = extract_patch_files(
            di / "v5_patch" / "patches" / f"{sub}.patch"
        )
    unique_patched = sorted({f for files in patched_by_layer.values() for f in files})

    manifest = {
        "schema_version": 1,
        "dropin_version": "v5",
        "source_repo": "https://github.com/Harvester57/Frama-C-verification",
        "source_commit": git_rev_parse(ver_root, "HEAD"),
        "upstream_repo": "https://git.frama-c.com/pub/frama-c.git",
        "upstream_base_commit": git_rev_parse(FORK_ROOT, "master"),
        "core_count": len(manifest_cores),
        "builtin_eva_domains": [d for _, d in EVA_ADAPTERS],
        "patched_upstream_files": patched_by_layer,
        "patched_upstream_file_count": len(unique_patched),
        "cores": manifest_cores,
        "files": sorted(manifest_files, key=lambda x: x["path"]),
    }

    manifest_path = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"
    write_lf(manifest_path, json.dumps(manifest, indent=2) + "\n")
    print(
        f"[sync] synced {manifest['core_count']} verified cores, "
        f"{len(manifest['builtin_eva_domains'])} built-in Eva domains, "
        f"{len(manifest['files'])} tracked files -> {rel_posix(manifest_path)}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
