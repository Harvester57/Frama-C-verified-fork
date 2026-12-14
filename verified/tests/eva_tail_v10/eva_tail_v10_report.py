#!/usr/bin/env python3
"""Offline validation, composition & hygiene audit, replay (CLI C cases +
compiled .cmxs OCaml API probes), ptests comparison, and report generator for
dropin-integration/eva_tail_v10_patch/ (Layer v10: BuiltinsFloat_core #107/#110,
Cvalue_core assume_pointer/backward_binop, InoutSign_core #114--#116, and
BitwiseOffsm_core #35--#37/#39--#40 layered read-only on top of the 13-layer
48-core stack -> 50-core Frama-C 35.0~~dev).
"""

from __future__ import annotations

import hashlib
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

EVA_V10_SUBPATCHES = [
    "eva_v10_dune",
    "builtins_split_watch",
    "inout_domain_v10",
    "cvalue_fwd_bwd",
    "offsm_native_v10",
]

ALLOWED_PATH_PREFIXES = ("plugins/eva/src/",)

FORBIDDEN_PATH_PREFIXES = (
    "src/kernel/",
    "src/lib/",
    "share/libc/",
    "plugins/wp/",
    "plugins/region/",
    "src/lib/qed/",
)

EXTRACTED_CORES = [
    ("BuiltinsFloat_core", "builtins-float-verified/rocq/extracted/builtins_float_core_rocq", False),
    ("Cvalue_core", "cvalue-verified/rocq/extracted/cvalue_core_rocq", False),
    ("InoutSign_core", "inout-sign-verified/rocq/extracted/inout_sign_core_rocq", True),
    ("BitwiseOffsm_core", "bitwise-offsm-verified/rocq/extracted/bitwise_offsm_rocq", True),
]

# Expected live Rocq symbols per sub-patch (populated/finalized with Workers 1-3).
EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH: dict[str, list[str]] = {
    "builtins_split_watch": [
        "Builtins_float_core_rocq",
        "api_aux_split",
        "ocaml_max_int",
        "api_add_watch",
    ],
    "cvalue_fwd_bwd": [
        "Cvalue_core_rocq",
        "api_assume_pointer",
        "api_backward_binop",
    ],
    "inout_domain_v10": [
        "Inout_sign_core_rocq",
        "api_io",
        "api_io_view",
        "api_catenate",
        "api_io_assume",
        "api_io_entry_state",
        "api_io_finalize_call",
        "insert_itv",
        "itv_of_list",
    ],
    "offsm_native_v10": [
        "Bitwise_offsm_rocq",
        "api_ov_inject",
        "api_ov_read_bit",
        "mk_norm_slice",
        "slice_restrict",
        "ov_map2",
        "om_size",
        "ov_sign_bit",
        "ov_signed_default",
        "api_bw_store",
    ],
}

# Reproducer case registries.
CLI_CASES: list[dict[str, Any]] = [
    {
        "id": "bf-107-split-level-overflow",
        "issue": 107,
        "core": "BuiltinsFloat_core",
        "subpatch": "builtins_split_watch",
        "failure_class": "crash",
        "rocq_symbols": [
            "Builtins_float_core_rocq.api_aux_split",
            "Builtins_float_core_rocq.ocaml_max_int",
        ],
        "defects": [
            {
                "file": "builtins_cvalue/bf107_split_level_overflow.c",
                "args": ["-eva", "-eva-slevel", "8"],
                "native_check": {
                    "rc": 125,
                    "must_contain_any": [["Z.to_int", "Overflow"]],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": [
                        "Frama_C_show_each_x: {0}",
                        "Frama_C_show_each_x: {1}",
                        "Frama_C_show_each_x: {2}",
                        "Frama_C_show_each_x: {3}",
                    ],
                    "must_not_contain": ["Z.Overflow", "Z.to_int"],
                },
            }
        ],
        "controls": [
            {
                "file": "builtins_cvalue/bf107_split_level_control.c",
                "args": ["-eva", "-eva-slevel", "8"],
                "check": {
                    "rc": 0,
                    "must_contain": [
                        "Frama_C_show_each_split_x: {0}",
                        "Frama_C_show_each_split_x: {1}",
                        "Frama_C_show_each_split_x: {2}",
                        "Frama_C_show_each_split_x: {3}",
                        "Frama_C_show_each_unsplit_y: {0; 1; 2; 3}",
                    ],
                },
            }
        ],
    },
    {
        "id": "bf-110-watch-outside-fatal",
        "issue": 110,
        "core": "BuiltinsFloat_core",
        "subpatch": "builtins_split_watch",
        "failure_class": "crash",
        "rocq_symbols": [
            "Builtins_float_core_rocq.api_add_watch",
        ],
        "defects": [
            {
                "file": "builtins_cvalue/bf110_watch_outside_fatal.c",
                "args": ["-eva"],
                "native_check": {
                    "rc": 4,
                    "must_contain": ["Call to builtin Frama_C_watch_value failed"],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": ["Frama_C_show_each_after_watch: {4}"],
                    "must_not_contain": ["Call to builtin Frama_C_watch_value failed"],
                },
            }
        ],
        "controls": [
            {
                "file": "builtins_cvalue/bf110_watch_control.c",
                "args": ["-eva"],
                "check": {
                    "rc": 0,
                    "must_contain": ["Frama_C_show_each_watch_ctrl: {4}"],
                    "must_not_contain": ["Call to builtin Frama_C_watch_value failed"],
                },
            }
        ],
    },
    {
        "id": "inout-114-call-args",
        "issue": 114,
        "core": "InoutSign_core",
        "subpatch": "inout_domain_v10",
        "failure_class": "soundness",
        "rocq_symbols": [
            "Inout_sign_core_rocq.api_io_finalize_call",
            "Inout_sign_core_rocq.api_catenate",
            "Inout_sign_core_rocq.api_io_assume",
        ],
        "defects": [
            {
                "file": "inout_v10/io_114_call_args.c",
                "args": ["-kernel-verbose", "0", "-eva", "-eva-domains", "inout", "-eva-msg-key", "d-inout"],
                "native_check": {
                    "rc": 0,
                    "must_contain": [
                        r"Over inputs: \nothing",
                        r"Operational inputs: \nothing",
                    ],
                },
                "patched_check": {
                    "rc": 0,
                    "must_not_contain": [
                        r"Over inputs: \nothing",
                        r"Operational inputs: \nothing",
                    ],
                    "must_match_regex": [
                        r"Over inputs:[\s\S]*?\bg\b[\s\S]*?Sure outputs:",
                        r"Over inputs:[\s\S]*?\bh\b[\s\S]*?Sure outputs:",
                        r"Over inputs:[\s\S]*?\bfp\b[\s\S]*?Sure outputs:",
                        r"Operational inputs:[\s\S]*?\bg\b[\s\S]*?==END OF DUMP==",
                        r"Operational inputs:[\s\S]*?\bh\b[\s\S]*?==END OF DUMP==",
                    ],
                    "must_not_match_regex": [
                        r"Operational inputs:[\s\S]*?\bfp\b[\s\S]*?==END OF DUMP==",
                    ],
                },
            }
        ],
        "controls": [
            {
                "file": "inout_v10/io_114_ctrl_direct_assign.c",
                "args": ["-kernel-verbose", "0", "-eva", "-eva-domains", "inout", "-eva-msg-key", "d-inout"],
                "check": {
                    "rc": 0,
                    "must_contain": [
                        "Over outputs: sink Over inputs: g Sure outputs: sink Operational inputs: g",
                    ],
                },
            }
        ],
    },
    {
        "id": "inout-115-recursive-copies",
        "issue": 115,
        "core": "InoutSign_core",
        "subpatch": "inout_domain_v10",
        "failure_class": "soundness",
        "rocq_symbols": [
            "Inout_sign_core_rocq.api_io_finalize_call",
        ],
        "defects": [
            {
                "file": "inout_v10/io_115_recursive_copies.c",
                "args": [
                    "-kernel-verbose",
                    "0",
                    "-eva",
                    "-eva-domains",
                    "inout",
                    "-eva-msg-key",
                    "d-inout",
                    "-eva-unroll-recursive-calls",
                    "4",
                ],
                "native_check": {
                    "rc": 0,
                    "must_contain": [
                        r"\copy<l>[1]",
                        r"\copy<l>[2]",
                    ],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": [
                        r"Operational inputs: \nothing",
                    ],
                    "must_not_contain": [
                        r"\copy<l>[1]",
                        r"\copy<l>[2]",
                        r"\copy<",
                    ],
                    "must_match_regex": [
                        r"Sure outputs:[\s\S]*?\bg\b[\s\S]*?Operational inputs:",
                        r"Sure outputs:[\s\S]*?\bm\b[\s\S]*?Operational inputs:",
                    ],
                },
            }
        ],
        "controls": [
            {
                "file": "inout_v10/io_115_ctrl_nonrec_call.c",
                "args": ["-kernel-verbose", "0", "-eva", "-eva-domains", "inout", "-eva-msg-key", "d-inout"],
                "check": {
                    "rc": 0,
                    "must_contain": [
                        "Over inputs: m",
                        r"Operational inputs: \nothing",
                    ],
                    "must_not_contain": [r"\copy<"],
                    "must_match_regex": [
                        r"Sure outputs:[\s\S]*?\bg\b[\s\S]*?Operational inputs:",
                        r"Sure outputs:[\s\S]*?\bm\b[\s\S]*?Operational inputs:",
                    ],
                },
            }
        ],
    },
    {
        "id": "inout-116-entry-initializers",
        "issue": 116,
        "core": "InoutSign_core",
        "subpatch": "inout_domain_v10",
        "failure_class": "soundness",
        "rocq_symbols": [
            "Inout_sign_core_rocq.api_io_entry_state",
        ],
        "defects": [
            {
                "file": "inout_v10/io_116_entry_initializers.c",
                "args": ["-kernel-verbose", "0", "-eva", "-eva-domains", "inout", "-eva-msg-key", "d-inout"],
                "native_check": {
                    "rc": 0,
                    "must_contain": ["# inout:"],
                    "must_match_regex": [
                        r"Sure outputs:[\s\S]*?\bsrc\b[\s\S]*?Operational inputs:",
                        r"Sure outputs:[\s\S]*?\bk\b[\s\S]*?Operational inputs:",
                    ],
                },
                "patched_check": {
                    "rc": 0,
                    "must_contain": [
                        r"Over outputs: k Over inputs: \nothing Sure outputs: k Operational inputs: \nothing",
                    ],
                    "must_not_match_regex": [
                        r"Sure outputs:[\s\S]*?\bsrc\b[\s\S]*?Operational inputs:",
                    ],
                },
            }
        ],
        "controls": [
            {
                "file": "inout_v10/io_116_ctrl_zero_init.c",
                "args": ["-kernel-verbose", "0", "-eva", "-eva-domains", "inout", "-eva-msg-key", "d-inout"],
                "check": {
                    "rc": 0,
                    "must_contain": [
                        r"Over outputs: k Over inputs: \nothing Sure outputs: k Operational inputs: \nothing",
                    ],
                },
            }
        ],
    },
]

# Compiled .cmxs OCaml API probes loaded via `frama-c -no-unicode -load-module <probe.cmxs>`.
# Each probe writes JSON to the named env var:
#   {"probes": [{"issue": int|str, "id": str, "defect_reproduced": bool,
#                "control_ok": bool, "defect_detail": str, "control_detail": str}]}
OCAML_PROBES: list[dict[str, Any]] = [
    {
        "name": "cvalue_fwd_bwd_probe",
        "file": "builtins_cvalue/cvalue_fwd_bwd_probe.ml",
        "env_var": "V10_CVALUE_PROBE_OUT",
        "core": "Cvalue_core",
        "subpatch": "cvalue_fwd_bwd",
        "expected_ids": [
            "cvalue-assume-pointer-float",
            "cvalue-backward-binop-float",
        ],
    },
    {
        "name": "offsm_v10_probe",
        "file": "offsm_v10/offsm_v10_probe.ml",
        "env_var": "V10_OFFSM_PROBE_OUT",
        "core": "BitwiseOffsm_core",
        "subpatch": "offsm_native_v10",
        "expected_ids": [
            "offsm-35-merge-list-neg-rem",
            "offsm-36-read-bit-uninit-zero",
            "offsm-37-signed-cast-botvalue",
            "offsm-39-merge-list-mismatch",
            "offsm-40-domain-store-top-size",
        ],
    },
]

# Additional end-to-end CLI smoke controls exercised on both native and patched.
CLI_SMOKE_CONTROLS: list[dict[str, Any]] = [
    {
        "id": "offsm-bitwise-cli-control",
        "core": "BitwiseOffsm_core",
        "subpatch": "offsm_native_v10",
        "file": "offsm_v10/offsm_bitwise_cli_control.c",
        "args": ["-eva", "-eva-domains", "bitwise"],
        "check": {
            "rc": 0,
            "must_contain": [
                "Frama_C_show_each_bitwise_ctrl:",
                "{10813530}",
                "{-1}",
                "{66}",
            ],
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


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    v10_dir = root / "dropin-integration" / "eva_tail_v10_patch"
    patches_dir = v10_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_v10: set[str] = set()
    added_by_sub: dict[str, list[str]] = {}
    errors: list[str] = []

    for sub in EVA_V10_SUBPATCHES:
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
        overlap = all_v10 & fs
        if overlap:
            errors.append(f"overlap between eva_tail_v10 sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if any(f.startswith(pref) for pref in FORBIDDEN_PATH_PREFIXES):
                errors.append(f"sub-patch {sub} touches forbidden path: {f}")
            if not any(f.startswith(pref) for pref in ALLOWED_PATH_PREFIXES):
                errors.append(f"sub-patch {sub} touches path outside plugins/eva/src/: {f}")
        all_v10 |= fs
        subpatch_files[sub] = sorted(fs)
        added_by_sub[sub] = patch_added_lines(p)

    # Hygiene checks on added patch lines: no unit -> bool probes, no ignore on Rocq, no dead branches
    for sub, lines in added_by_sub.items():
        blob = "\n".join(lines)
        if re.search(r"val\s+[a-z0-9_]+\s*:\s*unit\s*->\s*bool\b", blob):
            errors.append(f"sub-patch {sub} declares a forbidden unit -> bool constant probe")
        ignore_rocq = [
            ln
            for ln in lines
            if re.search(
                r"\bignore\s*\([^)]*(?:_rocq|Builtins_float_core|Cvalue_core|Inout_sign_core|Bitwise_offsm)",
                ln,
            )
        ]
        if ignore_rocq:
            errors.append(f"sub-patch {sub} ignores a Rocq output: {ignore_rocq[:3]}")
        for m in re.finditer(r"\bthen\s+(\S+)\s+else\s+(\S+)", blob):
            if m.group(1) == m.group(2):
                errors.append(f"sub-patch {sub} has dead-coded branch: {m.group(0)}")
        for sym in EXPECTED_LIVE_SYMBOLS_BY_SUBPATCH.get(sub, []):
            if sym not in blob:
                errors.append(f"sub-patch {sub} missing expected live Rocq symbol: {sym}")

    # Verify extracted core hygiene (read-only across all 4 wired cores)
    hygiene: dict[str, dict[str, int]] = {}
    for cname, stem, forbid_float_shim in EXTRACTED_CORES:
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
            "float_shim": len(re.findall(r"\bFloat_shim\b", combined)),
            "ml_lines": len(ml_txt.splitlines()),
            "mli_lines": len(mli_txt.splitlines()),
        }
        hygiene[cname] = counts
        for k in ("obj_magic", "assert_false", "phys_eq", "mutable_ref"):
            if counts[k] != 0:
                errors.append(f"hygiene violation in {cname}: {k}={counts[k]}")
        if forbid_float_shim and counts["float_shim"] != 0:
            errors.append(f"unexpected Float_shim reference in {cname}: {counts['float_shim']}")

    # Verify zarith_shim.ml SHA-256 parity across fval-verified, inout-sign-verified, bitwise-offsm-verified
    z_ref = root / "fval-verified" / "rocq" / "zarith_shim.ml"
    if not z_ref.exists():
        errors.append(f"missing shared zarith_shim.ml: {z_ref}")
    else:
        ref_hash = hashlib.sha256(z_ref.read_bytes()).hexdigest()
        for stage in ("inout-sign-verified", "bitwise-offsm-verified"):
            z_stage = root / stage / "rocq" / "zarith_shim.ml"
            if not z_stage.exists():
                errors.append(f"missing zarith_shim.ml in {stage}")
            elif hashlib.sha256(z_stage.read_bytes()).hexdigest() != ref_hash:
                errors.append(f"zarith_shim.ml SHA-256 mismatch between fval-verified and {stage}")

    # Verify zero vendored extracted files under dropin-integration/eva_tail_v10_patch
    vendored = [str(p.relative_to(root)) for p in v10_dir.rglob("*_rocq.ml*")]
    if vendored:
        errors.append(f"vendored extracted files forbidden in dropin-integration: {vendored}")

    # Verify all referenced reproducer, control, probe, and smoke files exist and are LF-only
    repro_root = v10_dir / "reproducers"
    referenced_repros: set[str] = set()
    for case in CLI_CASES:
        for entry in case["defects"]:
            referenced_repros.add(entry["file"])
        for entry in case["controls"]:
            referenced_repros.add(entry["file"])
    for probe in OCAML_PROBES:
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
        "subpatch_count": len(EVA_V10_SUBPATCHES),
        "total_touched_files": len(all_v10),
        "subpatch_files": subpatch_files,
        "expected_symbols_verified": total_expected_syms - len(missing_syms),
        "expected_symbols_total": total_expected_syms,
        "extracted_hygiene": hygiene,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    print(
        f"[composition] OK: {len(EVA_V10_SUBPATCHES)} sub-patches, "
        f"{len(all_v10)} files under plugins/eva/src/, "
        f"{total_expected_syms}/{total_expected_syms} live Rocq symbols verified, "
        f"all 4 cores hygiene-clean"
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


def run_framac_cli(
    src_file: pathlib.Path | None,
    args: list[str],
    timeout: int,
    cwd: pathlib.Path,
    extra_env: dict[str, str] | None = None,
) -> tuple[int, str]:
    cmd = ["frama-c", "-no-unicode", *args]
    if src_file is not None:
        cmd.append(str(src_file))
    return _run_cmd(cmd, cwd=cwd, timeout=timeout, extra_env=extra_env)


def run_ocaml_probe(
    probe_spec: dict[str, Any],
    repro_root: pathlib.Path,
    work_dir: pathlib.Path,
    timeout: int = 60,
) -> list[dict[str, Any]]:
    ml_src = repro_root / probe_spec["file"]
    if not ml_src.exists():
        raise FileNotFoundError(f"missing OCaml probe source: {ml_src}")
    stem = ml_src.stem
    local_ml = work_dir / f"{stem}.ml"
    shutil.copy2(ml_src, local_ml)
    cmxs = work_dir / f"{stem}.cmxs"
    out_json = work_dir / f"{stem}.json"

    ocamlfind_cmd = ["ocamlfind"] if shutil.which("ocamlfind") is not None else ["opam", "exec", "--", "ocamlfind"]
    packages = probe_spec.get("packages", "zarith,frama-c.kernel,frama-c-eva.core")
    rc, out = _run_cmd(
        [
            *ocamlfind_cmd,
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
    rc, out = _run_cmd(
        ["frama-c", "-no-unicode", *extra_args, "-load-module", str(cmxs), str(dummy_c)],
        cwd=work_dir,
        timeout=timeout,
        extra_env={probe_spec["env_var"]: str(out_json)},
    )
    if rc != 0 or not out_json.exists():
        raise RuntimeError(f"failed to execute {cmxs.name} (exit={rc}):\n{out}")
    data = json.loads(out_json.read_text(encoding="utf-8"))
    probes = data.get("probes")
    if not isinstance(probes, list):
        raise RuntimeError(f"malformed probe JSON in {out_json}: missing 'probes' list")
    return probes


def cmd_replay(root: pathlib.Path, mode: str, out_path: pathlib.Path) -> int:
    if mode not in ("native", "patched"):
        print(f"invalid mode: {mode}", file=sys.stderr)
        return 2
    repro_root = root / "dropin-integration" / "eva_tail_v10_patch" / "reproducers"
    is_native = mode == "native"

    results: list[dict[str, Any]] = []
    defect_ok = 0
    control_ok = 0
    crashes = 0

    with tempfile.TemporaryDirectory(prefix=f"eva_tail_v10_replay_{mode}_") as td:
        work_dir = pathlib.Path(td)

        # 1. CLI C reproducers and paired controls
        for case in CLI_CASES:
            cid = str(case["id"])
            timeout = int(case.get("timeout", 60))

            d_runs = []
            d_all_pass = True
            for d_entry in case["defects"]:
                target = repro_root / d_entry["file"]
                rc, out = run_framac_cli(target, list(d_entry.get("args", [])), timeout, work_dir, d_entry.get("env"))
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
                rc, out = run_framac_cli(target, list(c_entry.get("args", [])), timeout, work_dir, c_entry.get("env"))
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
            if not d_all_pass:
                for r in d_runs:
                    if not r["pass"]:
                        print(f"       defect {r['file']} FAIL: {r['reasons']}")
                        print("       tail:", "\n       ".join(r["tail"].splitlines()[-8:]))
            if not c_all_pass:
                for r in c_runs:
                    if not r["pass"]:
                        print(f"       ctrl   {r['file']} FAIL: {r['reasons']}")
                        print("       tail:", "\n       ".join(r["tail"].splitlines()[-8:]))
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
        for probe_spec in OCAML_PROBES:
            probe_entries = run_ocaml_probe(probe_spec, repro_root, work_dir)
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
                        "kind": "ocaml_probe",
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

        # 3. End-to-end CLI smoke controls
        smoke_results: list[dict[str, Any]] = []
        smoke_ok = 0
        for sc in CLI_SMOKE_CONTROLS:
            target = repro_root / sc["file"]
            rc, out = run_framac_cli(target, list(sc.get("args", [])), int(sc.get("timeout", 60)), work_dir)
            ok, reasons = check_output(rc, out, sc["check"])
            if ok:
                smoke_ok += 1
            if rc != 0:
                crashes += 1
            tag = "OK" if ok else "FAIL"
            print(f"[{mode}] {tag:4s} {'smoke':>6s} {sc['id']:42s} pass={ok} rc={rc}")
            if not ok:
                print(f"       smoke {sc['file']} FAIL: {reasons}")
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
    summary = {
        "mode": mode,
        "total_cases": total,
        "defect_pass": defect_ok,
        "control_pass": control_ok,
        "cli_smoke_total": len(smoke_results),
        "cli_smoke_pass": smoke_ok,
        "cli_smoke_controls": smoke_results,
        "crashes": crashes,
        "all_passed": (
            total > 0 and defect_ok == total and control_ok == total and smoke_ok == len(smoke_results) and crashes == 0
        ),
        "cases": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(
        f"[{mode}] TOTAL: defects={defect_ok}/{total} controls={control_ok}/{total} "
        f"smoke={smoke_ok}/{len(smoke_results)} crashes={crashes}"
    )
    return 0 if summary["all_passed"] else 1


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


def cmd_report(root: pathlib.Path, out_dir: pathlib.Path, out_json: pathlib.Path) -> int:
    comp = json.loads((out_dir / "composition_check.json").read_text(encoding="utf-8"))
    nat_replay = json.loads((out_dir / "native/eva_tail_v10_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/eva_tail_v10_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/eva_tail_v10_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    glue_probe_log = out_dir / "patched/glue_upgrade_probe.log"
    glue_probe_ok = glue_probe_log.exists() and "GLUE_UPGRADE_24_OF_24=OK" in glue_probe_log.read_text(encoding="utf-8")

    v9_path = out_dir / "patched/eva_gap_v9_replay.json"
    v9_data = json.loads(v9_path.read_text(encoding="utf-8")) if v9_path.exists() else None
    v9_ok = False
    v9_summary = None
    if v9_data is not None:
        v9_ok = bool(v9_data.get("all_passed", False)) and v9_data.get("crashes", 1) == 0 and glue_probe_ok
        v9_summary = {
            "total": v9_data["total_cases"],
            "fixed": v9_data["defect_pass"],
            "controls_passed": v9_data["control_pass"],
            "crashes": v9_data["crashes"],
            "glue_probe_24_of_24": glue_probe_ok,
            "all_passed": v9_ok,
        }

    eva_ext_path = out_dir / "patched/eva_ext_replay.json"
    eva_ext_data = json.loads(eva_ext_path.read_text(encoding="utf-8")) if eva_ext_path.exists() else None
    eva_ext_ok = False
    eva_ext_summary = None
    if eva_ext_data is not None:
        eva_ext_ok = bool(eva_ext_data.get("all_passed", False)) and eva_ext_data.get("crashes", 1) == 0
        eva_ext_summary = {
            "total": eva_ext_data["total_cases"],
            "fixed": eva_ext_data["defect_pass"],
            "controls_passed": eva_ext_data["control_pass"],
            "crashes": eva_ext_data["crashes"],
            "all_passed": eva_ext_ok,
        }

    overall_passed = (
        comp["passed"]
        and nat_replay["all_passed"]
        and pat_replay["all_passed"]
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and v9_ok
        and eva_ext_ok
    )

    report = {
        "passed": overall_passed,
        "layer": "eva_tail_v10_patch",
        "core_count": 50,
        "v10_new_library_cores": ["InoutSign_core", "BitwiseOffsm_core"],
        "v10_wired_cores": ["BuiltinsFloat_core", "Cvalue_core", "InoutSign_core", "BitwiseOffsm_core"],
        "build_seconds": build_seconds,
        "composition": comp,
        "native_replay": {
            "total_cases": nat_replay["total_cases"],
            "reproduced": nat_replay["defect_pass"],
            "controls_passed": nat_replay["control_pass"],
            "cli_smoke_total": nat_replay.get("cli_smoke_total", 0),
            "cli_smoke_pass": nat_replay.get("cli_smoke_pass", 0),
            "all_passed": nat_replay["all_passed"],
        },
        "patched_replay": {
            "total_cases": pat_replay["total_cases"],
            "fixed": pat_replay["defect_pass"],
            "controls_passed": pat_replay["control_pass"],
            "cli_smoke_total": pat_replay.get("cli_smoke_total", 0),
            "cli_smoke_pass": pat_replay.get("cli_smoke_pass", 0),
            "crashes": pat_replay["crashes"],
            "all_passed": pat_replay["all_passed"],
        },
        "eva_gap_v9_nonregression": v9_summary,
        "eva_ext_nonregression": eva_ext_summary,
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
        f"v9b={v9_summary} eva_ext={eva_ext_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: eva_tail_v10_report.py <check-composition|replay|report> ...", file=sys.stderr)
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
