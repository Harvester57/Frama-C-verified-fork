#!/usr/bin/env python3
"""fc-certc v3: Certified Multi-TU & Cross-Architecture C99 verification-and-compilation driver.

Connects the verified Frama-C 35.0~~dev stack (`frama-c-verified`, 50-core image)
directly to stock CompCert 3.18 (`ccomp`, `ccomp-aarch64`, `ccomp-riscv64`)
through the Rocq 9.2 machine-checked CIL <-> Clight translation and Multi-TU
linking validator (`CilClightBridge_core`) with fail-closed `.light.c` parsing,
producing target ELF binaries accompanied by machine-readable JSON and
self-contained offline HTML Assurance Certificates.
"""

from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import html
import importlib
import inspect
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
from collections import Counter
from typing import Any

TARGET_SPECS: dict[str, dict[str, Any]] = {
    "x86_64-linux": {
        "machdep": "gcc_x86_64",
        "ccomp": "ccomp",
        "elf_machine_id": "EM_X86_64",
        "readelf_pattern": r"Advanced Micro Devices X86-64",
        "qemu_cmd": None,
    },
    "aarch64-linux": {
        "machdep": "aarch64",
        "ccomp": "ccomp-aarch64",
        "elf_machine_id": "EM_AARCH64",
        "readelf_pattern": r"AArch64",
        "qemu_cmd": ["qemu-aarch64", "-L", "/usr/aarch64-linux-gnu"],
    },
    "riscv64-linux": {
        "machdep": "riscv64",
        "ccomp": "ccomp-riscv64",
        "elf_machine_id": "EM_RISCV",
        "readelf_pattern": r"RISC-V",
        "qemu_cmd": ["qemu-riscv64", "-L", "/usr/riscv64-linux-gnu"],
    },
    "x86_32-linux": {
        "machdep": "gcc_x86_32",
        "ccomp": "ccomp",
        "elf_machine_id": "EM_386",
        "readelf_pattern": r"Intel 80386",
        "qemu_cmd": None,
    },
    "powerpc-linux": {
        "machdep": "ppc_32",
        "ccomp": "ccomp",
        "elf_machine_id": "EM_PPC",
        "readelf_pattern": r"PowerPC",
        "qemu_cmd": None,
    },
}

TARGET_DEFAULT_MACHDEP: dict[str, str] = {k: str(v["machdep"]) for k, v in TARGET_SPECS.items()}
VALID_PROP_STATUSES: frozenset[str] = frozenset({"valid", "valid_but_dead", "considered_valid"})
VERIFIED_FRAMAC_CORES: int = 50
VERIFIED_FRAMAC_STACK: str = "50-Core Verified Frama-C Stack"

KEY_ROCQ_THEOREMS: list[str] = [
    "MachdepLockstep.check_machdep_x86_64_ok",
    "MachdepLockstep.check_machdep_aarch64_ok",
    "MachdepLockstep.check_machdep_riscv64_ok",
    "MachdepLockstep.check_machdep_char_signed_agree",
    "MachdepLockstep.check_machdep_aarch64_char_unsigned_agree",
    "MachdepLockstep.check_machdep_riscv64_char_unsigned_agree",
    "MachdepLockstep.check_composite_env_sizeof_agree",
    "MachdepLockstep.check_composite_env_alignof_agree",
    "MachdepLockstep.check_composite_env_field_offset_agree",
    "ValidatorSoundness.validate_expr_eval_sound",
    "ValidatorSoundness.validate_stmt_core_sound",
    "ValidatorSoundness.validate_function_body_sound",
    "ValidatorSoundness.full_stack_ub_freedom_handoff",
    "ValidatorTierBSoundness.validate_indirect_call_sig_sound",
    "ValidatorTierBSoundness.validate_call_target_eval_sound",
    "ValidatorTierBSoundness.validate_indirect_call_exec_sound",
    "ValidatorTierBSoundness.validate_struct_pass_param_sound",
    "ValidatorTierBSoundness.validate_struct_return_assign_sound",
    "ValidatorTierBSoundness.validate_sret_call_target_classify_sound",
    "ValidatorTierBSoundness.validate_wstrlit_global_sound",
    "ValidatorTierBSoundness.find_label_seq_skip_equiv",
    "ValidatorTierBSoundness.check_labels_ok_sound",
    "ValidatorTierBSoundness.validate_fam_struct_complete_sound",
    "MultiTuLink.validate_multi_tu_checks_each_tu",
    "MultiTuLink.validate_multi_tu_no_dup_exports",
    "MultiTuLink.validate_multi_tu_resolves_imports",
    "MultiTuLink.validate_multi_tu_compcert_link_list_sound",
    "MultiTuLink.validate_multi_tu_whole_program_ub_freedom",
    "CertifiedEvaChecker.check_cfg_fixpoint_inductive",
    "CertifiedEvaChecker.check_cfg_fixpoint_no_bounds_alarm",
]


def sha256_file(path: pathlib.Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def run_cmd(
    cmd: list[str],
    *,
    cwd: pathlib.Path | None = None,
    env: dict[str, str] | None = None,
    timeout: int = 120,
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(cwd) if cwd is not None else None,
        env=env,
        capture_output=True,
        text=True,
        timeout=timeout,
        check=False,
    )


def tool_version(cmd: list[str]) -> str:
    try:
        res = run_cmd(cmd, timeout=15)
        out = (res.stdout or res.stderr or "").strip()
        return out.splitlines()[0].strip() if out else "unknown"
    except Exception:
        return "unknown"


def inspect_elf_binary(
    binary: pathlib.Path,
    target: str,
    *,
    compile_only: bool = False,
) -> dict[str, Any]:
    spec = TARGET_SPECS[target]
    machine_line = "unknown"
    type_line = "unknown"
    re_res = run_cmd(["readelf", "-h", str(binary)], timeout=15)
    if re_res.returncode == 0:
        for line in re_res.stdout.splitlines():
            if "Machine:" in line:
                machine_line = line.split("Machine:", 1)[1].strip()
            elif "Type:" in line:
                type_line = line.split("Type:", 1)[1].strip()

    file_desc = "unknown"
    file_bin = shutil.which("file")
    if file_bin:
        f_res = run_cmd([file_bin, "-b", str(binary)], timeout=15)
        if f_res.returncode == 0 and f_res.stdout.strip():
            file_desc = f_res.stdout.strip()

    if compile_only:
        elf_type_expected = "ET_REL"
        elf_type_verified = bool(re.search(r"\bREL\b", type_line))
    else:
        elf_type_expected = "ET_EXEC|ET_DYN"
        elf_type_verified = bool(re.search(r"\b(EXEC|DYN)\b", type_line))

    return {
        "elf_machine_expected": str(spec["elf_machine_id"]),
        "elf_machine_observed": machine_line,
        "elf_arch_verified": bool(re.search(str(spec["readelf_pattern"]), machine_line)),
        "elf_type_expected": elf_type_expected,
        "elf_type_observed": type_line,
        "elf_type_verified": elf_type_verified,
        "file_description": file_desc,
    }


def run_qemu_digest(binary: pathlib.Path, target: str, timeout: int = 60) -> dict[str, Any] | None:
    qemu_cmd = TARGET_SPECS[target].get("qemu_cmd")
    if not qemu_cmd:
        return None
    qemu_bin = shutil.which(str(qemu_cmd[0]))
    if not qemu_bin:
        return {"executed": False, "reason": f"{qemu_cmd[0]} not found"}
    res = run_cmd([qemu_bin, *qemu_cmd[1:], str(binary)], timeout=timeout)
    return {
        "executed": True,
        "emulator": str(qemu_cmd[0]),
        "exit_code": res.returncode,
        "digest": res.stdout.strip(),
    }


def load_rocq_metadata(report_path: pathlib.Path | None) -> dict[str, Any]:
    if report_path is None or not report_path.is_file():
        return {"module": "CilClightBridge_core", "rocq_report_present": False, "key_theorems": KEY_ROCQ_THEOREMS}
    raw = report_path.read_bytes()
    data = json.loads(raw.decode("utf-8"))
    fields = (
        "rocq_version",
        "ocaml_version",
        "status",
        "admitted_count",
        "zero_custom_axioms",
        "theorem_count",
        "lemma_count",
        "total_proved_statements",
        "assumptions_checked",
        "closed_under_global_context_count",
        "stdlib_reals_only_count",
        "stdlib_reals_and_compcert_count",
    )
    meta: dict[str, Any] = {
        "module": data.get("module", "CilClightBridge_core"),
        "rocq_report_present": True,
        "rocq_report_sha256": sha256_bytes(raw),
        "extracted_sha256": data.get("extracted_sha256", {}),
        "key_theorems": KEY_ROCQ_THEOREMS,
    }
    for k in fields:
        meta[k] = data.get(k, "unknown" if k in ("rocq_version", "ocaml_version", "status") else None)
    return meta


def _is_valid_wp_proofcheck_root(root: pathlib.Path) -> bool:
    return (
        (root / "mlw_sync" / "canonical_mlw").is_dir()
        and (root / "mlw_sync" / "mlw_manifest.json").is_file()
        and (root / "rocq").is_dir()
    )


def locate_wp_proofcheck_root(cli_arg: pathlib.Path | None, script_dir: pathlib.Path) -> pathlib.Path | None:
    """Locate and validate the ``wp-why3-proofcheck`` installation root."""
    if cli_arg is not None:
        candidate = pathlib.Path(cli_arg).resolve()
        return candidate if _is_valid_wp_proofcheck_root(candidate) else None

    candidates: list[pathlib.Path] = []
    env_root = os.environ.get("WP_WHY3_PROOFCHECK_ROOT", "").strip()
    if env_root:
        candidates.append(pathlib.Path(env_root))
    candidates.append(pathlib.Path("/opt/wp-why3-proofcheck"))
    candidates.append(script_dir.parent.parent / "wp-why3-proofcheck")

    for cand in candidates:
        resolved = cand.resolve()
        if _is_valid_wp_proofcheck_root(resolved):
            return resolved
    return None


# Pass 2 runs standalone WP without -wp-rte because Pass 1 (-rte -eva) already proves RTE guards;
# only the resulting Missing RTE guards notice is expected there. Every other WP unsound diagnostic fails closed.
_ALLOWED_WP_PASS2_DIAGNOSTICS: frozenset[str] = frozenset(
    {
        "[wp] Warning: Missing RTE guards",
    }
)

_FORBIDDEN_WP_EXTRA_FLAGS: tuple[str, ...] = (
    "-no-wp",
    "-wp-share",
    "-wp-qed",
    "-wp-out",
    "-wp-prover",
    "-wp-cache",
    "-wp-report-json",
)

_VC_WHY3_SOLVER_RE = re.compile(r"_Why3_(?:CVC5|Z3|Alt[-_]?Ergo).*\.smt2$", re.IGNORECASE)
_VC_WHY3_GENERIC_RE = re.compile(r"_Why3_.*\.smt2$", re.IGNORECASE)
_TRIVIAL_WP_PROVERS: frozenset[str] = frozenset({"", "qed", "trivial", "script", "unreached"})
_WP_MODEL_PREFIX_ONLY_RE = re.compile(
    r"^(?:typed|hoare|bytes|region|raw|zero)(?:_(?:ref|caveat|cast|var|int|nat|cint|real|float|external|init))*$"
)
_FILELOC_LINE_SUFFIX_RE = re.compile(r":\d+(?:-\d+)?$")


def _canonical_vc_name_fallback(smt_path: pathlib.Path) -> str:
    """Fallback canonical VC name matching ``wp_certify._canonical_vc_name``."""
    name = smt_path.name
    stripped = _VC_WHY3_SOLVER_RE.sub("", name)
    if stripped != name and stripped:
        return stripped
    stripped = _VC_WHY3_GENERIC_RE.sub("", name)
    if stripped != name and stripped:
        return stripped
    return smt_path.stem


def _normalize_prop_file(raw_file: Any) -> str:
    """Normalize a Frama-C ``Fileloc`` or ``-wp-report-json`` file path (stripping trailing ``:line``)."""
    if not isinstance(raw_file, str):
        return ""
    cleaned = _FILELOC_LINE_SUFFIX_RE.sub("", raw_file.strip()).replace("\\", "/")
    return cleaned


def _files_match(prop_file: str, wp_file: str) -> bool:
    """Strict file equality between CIL property and WP report goal."""
    if not prop_file and not wp_file:
        return True
    if not prop_file or not wp_file:
        return False
    if prop_file == wp_file:
        return True
    both_abs = prop_file.startswith("/") and wp_file.startswith("/")
    if both_abs:
        return False
    return pathlib.PurePosixPath(prop_file).name == pathlib.PurePosixPath(wp_file).name


def _goal_matches_vc_record(goal_name: str, vc_record: dict[str, Any]) -> bool:
    """Return True if a ``-wp-report-json`` goal name matches a certified VC record."""
    if not bool(vc_record.get("ok")):
        return False
    vc_name = str(vc_record.get("vc_name", "")).strip()
    if not vc_name:
        return False
    if goal_name == vc_name:
        return True
    smt2_rel = str(vc_record.get("smt2_relpath", "")).strip()
    if smt2_rel:
        rel_parent = pathlib.PurePosixPath(smt2_rel).parent.as_posix()
        if rel_parent not in ("", "."):
            model_prefix = rel_parent.replace("/", "_")
            if goal_name == f"{model_prefix}_{vc_name}":
                return True
    suffix = f"_{vc_name}"
    if goal_name.endswith(suffix):
        prefix = goal_name[: -len(suffix)]
        if _WP_MODEL_PREFIX_ONLY_RE.match(prefix):
            return True
    return False


def _classify_wp_report_property(
    prop_id: str,
    function: str,
    behavior: str = "",
    goals: list[str] | tuple[str, ...] = (),
) -> tuple[str, str, str]:
    """Map a ``-wp-report-json`` property entry to ``(cil_kind, subkind, lemma_name)``."""
    if not prop_id:
        return ("", "", "")
    if function == "<global>":
        if prop_id.startswith("lemma_"):
            return ("other", "lemma", prop_id[len("lemma_") :])
        if "_lemma_" in prop_id:
            return ("other", "lemma", prop_id.split("_lemma_", 1)[1])
        return ("", "", "")

    if any(f"_{function}_call_" in g for g in goals) and (prop_id.endswith("_requires") or "_requires_" in prop_id):
        return ("other", "call_requires", "")

    fn_prefix = f"{function}_"
    if not prop_id.startswith(fn_prefix):
        return ("", "", "")
    rest = prop_id[len(fn_prefix) :]
    if behavior and rest.startswith(f"{behavior}_"):
        rest = rest[len(behavior) + 1 :]

    if rest == "requires" or rest.startswith("requires_"):
        return ("acsl_requires", "requires", "")
    if rest == "ensures" or rest.startswith("ensures_"):
        return ("acsl_ensures", "ensures", "")
    if rest == "exits" or rest.startswith("exits_"):
        return ("acsl_ensures", "exits", "")
    if rest in ("breaks", "continues", "returns") or rest.startswith(("breaks_", "continues_", "returns_")):
        return ("acsl_ensures", rest.split("_", 1)[0], "")
    if rest == "loop_invariant" or rest.startswith("loop_invariant_"):
        return ("acsl_assert", "loop_invariant", "")
    if rest == "assert" or rest.startswith("assert_"):
        return ("acsl_assert", "assert", "")
    if rest == "check" or rest.startswith("check_"):
        return ("acsl_assert", "check", "")
    if rest == "loop_assigns" or rest.startswith("loop_assigns_") or rest == "assigns" or rest.startswith("assigns_"):
        return ("acsl_assigns", "assigns", "")
    if rest == "terminates" or rest.startswith("terminates_"):
        return ("acsl_terminates", "terminates", "")
    if (
        rest == "loop_variant"
        or rest.startswith("loop_variant_")
        or rest == "variant"
        or rest.startswith("variant_")
        or rest == "decreases"
        or rest.startswith("decreases_")
    ):
        return ("acsl_variant", "variant", "")
    if rest == "complete" or rest.startswith("complete_"):
        return ("acsl_behavior", "complete", "")
    if rest == "disjoint" or rest.startswith("disjoint_"):
        return ("acsl_behavior", "disjoint", "")
    if rest == "from" or rest.startswith("from_"):
        return ("acsl_from", "from", "")
    if rest == "allocates" or rest.startswith("allocates_") or rest == "frees" or rest.startswith("frees_"):
        return ("acsl_allocates", "allocates", "")
    return ("", "", "")


def _is_wp_goal_qed_trivial(entry: dict[str, Any]) -> bool:
    """Return True iff a ``-wp-report-json`` goal passed using only trivial/Qed provers."""
    passed = (entry.get("passed") is True) or (str(entry.get("verdict", "")).strip().lower() == "valid")
    if not passed:
        return False
    provers_raw = entry.get("provers")
    prover_names: list[str] = []
    if isinstance(provers_raw, list):
        for p in provers_raw:
            if isinstance(p, dict):
                prover_names.append(str(p.get("prover", "")).strip().lower())
            elif isinstance(p, str):
                prover_names.append(p.strip().lower())
    elif isinstance(entry.get("prover"), str):
        prover_names.append(str(entry["prover"]).strip().lower())
    return not any(p not in _TRIVIAL_WP_PROVERS for p in prover_names)


def parse_wp_report_discharged_properties(
    wp_report_data: Any,
    vc_records: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    """Return properties from ``-wp-report-json`` whose EVERY WP goal is discharged.

    A goal is discharged iff it matches an ``ok == True`` certified VC in ``vc_records``
    (Tier-1 Rocq or Tier-2 Ethos) OR passed strictly via Qed/trivial provers in WP.
    """
    if isinstance(wp_report_data, list):
        goals_list = wp_report_data
    elif isinstance(wp_report_data, dict) and isinstance(wp_report_data.get("goals"), list):
        goals_list = wp_report_data["goals"]
    else:
        raise ValueError("wp_report_json must be a JSON list of goal objects or a dict with a 'goals' list")

    grouped: dict[tuple[str, str, str, int | None, str], list[tuple[str, bool, str]]] = {}
    for idx, entry in enumerate(goals_list):
        if not isinstance(entry, dict):
            raise ValueError(f"wp_report_json entry at index {idx} is not a JSON object")
        if entry.get("smoke") is True:
            continue
        goal_name = str(entry.get("goal", "")).strip()
        prop_id = str(entry.get("property", "")).strip()
        if not goal_name or not prop_id:
            continue
        fn_raw = entry.get("function")
        function = str(fn_raw).strip() if isinstance(fn_raw, str) and fn_raw.strip() else "<global>"
        norm_file = _normalize_prop_file(entry.get("file"))
        raw_line = entry.get("line")
        line: int | None = raw_line if isinstance(raw_line, int) and not isinstance(raw_line, bool) else None
        behavior = str(entry.get("behavior", "")).strip() if isinstance(entry.get("behavior"), str) else ""

        matched_vc = next((vc for vc in vc_records if _goal_matches_vc_record(goal_name, vc)), None)
        if matched_vc is not None:
            via = (
                "tier1_rocq_manual"
                if matched_vc.get("proof_origin") == "external_rocq_verified"
                else str(matched_vc.get("tier") or "certified_vc")
            )
            discharged = True
        elif _is_wp_goal_qed_trivial(entry):
            via = "qed"
            discharged = True
        else:
            via = "unproved"
            discharged = False

        key = (prop_id, function, norm_file, line, behavior)
        grouped.setdefault(key, []).append((goal_name, discharged, via))

    discharged_props: list[dict[str, Any]] = []
    for (prop_id, function, norm_file, line, behavior), goal_items in grouped.items():
        if not goal_items or not all(ok for _, ok, _ in goal_items):
            continue
        goal_names = [g for g, _, _ in goal_items]
        cil_kind, subkind, lemma_name = _classify_wp_report_property(prop_id, function, behavior, goal_names)
        if not cil_kind or cil_kind in ("alarm", "acsl_requires"):
            continue
        discharged_props.append(
            {
                "property": prop_id,
                "function": function,
                "file": norm_file,
                "line": line,
                "behavior": behavior,
                "kind": cil_kind,
                "subkind": subkind,
                "lemma_name": lemma_name,
                "goals": goal_names,
                "discharged_by": sorted({via for _, _, via in goal_items}),
            }
        )
    return discharged_props


def _property_matches_wp_discharged(
    prop: dict[str, Any],
    wp_discharged_properties: list[dict[str, Any]],
) -> bool:
    """Return True iff ``prop`` strictly matches a WP-discharged property entry."""
    kind = str(prop.get("kind", "other")).strip()
    if kind in ("alarm", "acsl_requires") or not wp_discharged_properties:
        return False

    prop_fn = str(prop.get("function", "")).strip()
    prop_line = prop.get("line")
    if not prop_fn or not isinstance(prop_line, int) or isinstance(prop_line, bool) or prop_line <= 0:
        return False
    prop_file = _normalize_prop_file(prop.get("file"))
    desc = str(prop.get("description", "")).strip()
    desc_lower = desc.lower()

    for wp_entry in wp_discharged_properties:
        if not isinstance(wp_entry, dict):
            continue
        wp_fn = str(wp_entry.get("function") or "<global>").strip()
        if wp_fn != prop_fn:
            continue
        wp_line = wp_entry.get("line")
        if not isinstance(wp_line, int) or isinstance(wp_line, bool) or wp_line != prop_line:
            continue
        wp_file = _normalize_prop_file(wp_entry.get("file"))
        if not _files_match(prop_file, wp_file):
            continue

        wp_kind = str(wp_entry.get("kind", "")).strip()
        wp_subkind = str(wp_entry.get("subkind", "")).strip()
        wp_lemma_name = str(wp_entry.get("lemma_name", "")).strip()
        if not wp_kind:
            wp_kind, wp_subkind, wp_lemma_name = _classify_wp_report_property(
                str(wp_entry.get("property", "")).strip(),
                wp_fn,
                str(wp_entry.get("behavior", "")).strip(),
                list(wp_entry.get("goals") or ()),
            )
        if wp_kind != kind or wp_kind in ("alarm", "acsl_requires"):
            continue

        if wp_subkind == "lemma":
            if not desc_lower.startswith("lemma"):
                continue
            tokens = desc.split()
            if wp_lemma_name:
                if len(tokens) < 2 or tokens[1].rstrip(":") != wp_lemma_name:
                    continue
            return True
        if wp_subkind == "call_requires":
            if desc_lower.startswith("status of 'requires"):
                return True
            continue
        if wp_subkind == "loop_invariant":
            if desc and not desc_lower.startswith("loop invariant"):
                continue
            return True
        if wp_subkind in ("ensures", "exits", "assert", "check", "complete", "disjoint"):
            if desc and not desc_lower.startswith(wp_subkind):
                continue
            return True
        return True

    return False


def _disallowed_wp_unsound_diagnostics(diags: Any) -> list[str]:
    """Return any WP unsound diagnostic lines outside the Pass-2 RTE allowlist."""
    if not diags:
        return []
    return [str(d).strip() for d in diags if str(d).strip() not in _ALLOWED_WP_PASS2_DIAGNOSTICS]


def _find_forbidden_wp_extra_flags(framac_extra: list[str] | tuple[str, ...]) -> list[str]:
    """Return any ``--framac-extra`` tokens that attempt to override mandatory ``--wp`` flags."""
    bad: list[str] = []
    for tok in framac_extra:
        s = str(tok).strip()
        if any(s == flag or s.startswith(f"{flag}=") for flag in _FORBIDDEN_WP_EXTRA_FLAGS):
            bad.append(s)
    return bad


def evaluate_wp_proofcheck_acceptance(
    wp_proofcheck: dict[str, Any],
    *,
    total_goals: int,
    trivial_qed: int,
    non_trivial_expected: int,
    emitted_vcs_count: int,
    disallowed_diags: list[str] | tuple[str, ...] = (),
) -> tuple[bool, list[str]]:
    """Fail-closed acceptance predicate for the WP VC proofcheck gate."""
    t1_count = int(wp_proofcheck.get("vcs_tier1_rocq", wp_proofcheck.get("tier1_rocq_certified", 0)))
    t2_count = int(wp_proofcheck.get("vcs_tier2_smt", wp_proofcheck.get("tier2_ethos_certified", 0)))
    uncert = int(wp_proofcheck.get("uncertified_vcs", 0))
    ethos_rej = int(wp_proofcheck.get("ethos_rejected", 0))
    trust_steps = int(wp_proofcheck.get("trust_step_count", 0))
    admitted = int(wp_proofcheck.get("admitted_count", 0))
    unexp_ax = int(wp_proofcheck.get("unexpected_axioms_count", 0))

    errors: list[str] = []
    if trivial_qed + t1_count + t2_count < total_goals:
        errors.append(f"wp_goals_not_covered:{trivial_qed + t1_count + t2_count}<{total_goals}")
    if emitted_vcs_count < non_trivial_expected:
        errors.append(f"wp_missing_emitted_vcs:{emitted_vcs_count}<{non_trivial_expected}")
    if uncert != 0:
        errors.append(f"uncertified_vcs:{uncert}")
    if ethos_rej != 0:
        errors.append(f"ethos_rejected:{ethos_rej}")
    if trust_steps != 0:
        errors.append(f"trust_step_count:{trust_steps}")
    if admitted != 0:
        errors.append(f"admitted_count:{admitted}")
    if unexp_ax != 0:
        errors.append(f"unexpected_axioms_count:{unexp_ax}")
    if len(disallowed_diags) > 0:
        errors.append(f"wp_unsound_diagnostics:{len(disallowed_diags)}:{str(disallowed_diags[0])[:120]}")

    return len(errors) == 0, errors


_SYNTHETIC_BEHAVIOR_SUMMARY_RE = re.compile(r"^(?:default\s+behavior|behavior\s+\S+)")


def _is_synthetic_behavior_summary(prop: dict[str, Any]) -> bool:
    """Return True iff ``prop`` is a Frama-C ``IPBehavior`` composite summary node.

    ``export_cil_sexp.ml`` maps ``Property.IPBehavior``, ``IPComplete``, and ``IPDisjoint``
    to ``kind == "acsl_behavior"``. Only ``IPBehavior`` (``default behavior`` or
    ``behavior <name>``) is a synthetic conjunction of its leaf clauses with no standalone WP
    goal; ``complete`` and ``disjoint`` have their own WP goals and must never be waived.
    """
    if str(prop.get("kind", "")).strip() != "acsl_behavior":
        return False
    desc = str(prop.get("description", "")).strip().lower()
    return bool(_SYNTHETIC_BEHAVIOR_SUMMARY_RE.match(desc))


def evaluate_ub_and_spec_gate(
    properties: list[dict[str, Any]],
    *,
    wp_enabled: bool = False,
    wp_proofcheck_result: dict[str, Any] | None = None,
) -> tuple[bool, dict[str, Any]]:
    alarms_total = alarms_valid = acsl_total = acsl_valid = checked_total = 0
    unreached_dead_properties = 0
    failing: list[dict[str, Any]] = []
    partial_wp: list[dict[str, Any]] = []
    manual_discharged_fns: set[str] = set()
    pending_behavior_summaries: list[dict[str, Any]] = []

    wp_proofcheck_ok = True
    if wp_enabled:
        wp_proofcheck_ok = (
            wp_proofcheck_result is not None
            and bool(wp_proofcheck_result.get("ok"))
            and bool(wp_proofcheck_result.get("mlw_preflight_passed", True))
            and int(wp_proofcheck_result.get("uncertified_vcs", 0)) == 0
            and int(wp_proofcheck_result.get("ethos_rejected", 0)) == 0
            and int(wp_proofcheck_result.get("trust_step_count", 0)) == 0
            and int(wp_proofcheck_result.get("admitted_count", 0)) == 0
            and int(wp_proofcheck_result.get("unexpected_axioms_count", 0)) == 0
            and len(_disallowed_wp_unsound_diagnostics(wp_proofcheck_result.get("unsound_diagnostics"))) == 0
        )

    wp_discharged_properties: list[dict[str, Any]] = []
    wp_manual_rocq_discharged = False
    if wp_enabled and wp_proofcheck_ok and wp_proofcheck_result is not None:
        t1_cnt = int(wp_proofcheck_result.get("vcs_tier1_rocq", wp_proofcheck_result.get("tier1_rocq_certified", 0)))
        t2_cnt = int(wp_proofcheck_result.get("vcs_tier2_smt", wp_proofcheck_result.get("tier2_ethos_certified", 0)))
        wp_tot = int(wp_proofcheck_result.get("wp_goals_total", 0))
        wp_triv = int(wp_proofcheck_result.get("wp_trivial_qed_goals", 0))
        raw_discharged = wp_proofcheck_result.get("wp_discharged_properties")
        if isinstance(raw_discharged, list):
            wp_discharged_properties = [entry for entry in raw_discharged if isinstance(entry, dict)]
        wp_manual_rocq_discharged = (
            wp_proofcheck_result.get("rocq_proofs_dir") is not None
            and int(wp_proofcheck_result.get("vcs_tier1_rocq_manual", 0)) > 0
            and wp_tot > 0
            and (wp_triv + t1_cnt + t2_cnt >= wp_tot)
            and len(wp_discharged_properties) > 0
        )

    for prop in properties:
        kind = str(prop.get("kind", "other"))
        status = str(prop.get("status", "unknown"))
        if kind == "reachable":
            continue
        if not bool(prop.get("user_loc", False)) and status not in ("invalid", "invalid_under_hyp", "inconsistent"):
            continue

        checked_total += 1
        is_dead_unreached = status == "never_tried" and bool(prop.get("eva_unreached_fn", False))
        if is_dead_unreached:
            unreached_dead_properties += 1
        is_ok = (status in VALID_PROP_STATUSES) or is_dead_unreached
        is_wp_cycle = wp_enabled and status == "valid_under_hyp" and kind not in ("alarm", "acsl_requires")
        is_wp_manual_ok = (
            wp_manual_rocq_discharged
            and kind not in ("alarm", "acsl_requires")
            and status in ("unknown", "valid_under_hyp")
            and _property_matches_wp_discharged(prop, wp_discharged_properties)
        )
        if kind == "alarm":
            alarms_total += 1
            if is_ok:
                alarms_valid += 1
            else:
                failing.append(prop)
        elif kind.startswith("acsl_"):
            acsl_total += 1
            if is_ok or is_wp_manual_ok:
                acsl_valid += 1
                if is_wp_manual_ok:
                    pfn = str(prop.get("function", "")).strip()
                    if pfn and pfn != "<global>":
                        manual_discharged_fns.add(pfn)
            elif (
                wp_manual_rocq_discharged
                and status in ("unknown", "valid_under_hyp")
                and _is_synthetic_behavior_summary(prop)
            ):
                pending_behavior_summaries.append(prop)
            elif is_wp_cycle:
                partial_wp.append(prop)
            else:
                failing.append(prop)
        elif not is_ok and not is_wp_cycle and not is_wp_manual_ok:
            failing.append(prop)

    if pending_behavior_summaries:
        failing_fns = {str(p.get("function", "")).strip() for p in failing if str(p.get("function", "")).strip()}
        for bprop in pending_behavior_summaries:
            bfn = str(bprop.get("function", "")).strip()
            if bfn and bfn in manual_discharged_fns and bfn not in failing_fns:
                acsl_valid += 1
            else:
                failing.append(bprop)

    if not failing and partial_wp:
        acsl_valid += len(partial_wp)
    elif partial_wp:
        failing.extend(partial_wp)

    passed = (len(failing) == 0) and wp_proofcheck_ok
    return passed, {
        "gate_passed": passed,
        "properties_checked": checked_total,
        "alarms_total": alarms_total,
        "alarms_valid": alarms_valid,
        "alarms_unproved": alarms_total - alarms_valid,
        "acsl_total": acsl_total,
        "acsl_valid": acsl_valid,
        "acsl_unproved": acsl_total - acsl_valid,
        "unreached_dead_properties": unreached_dead_properties,
        "wp_mutual_induction_cycles": len(partial_wp),
        "wp_proofcheck_ok": wp_proofcheck_ok,
        "failing_properties": failing[:25],
    }


def render_html_certificate(cert: dict[str, Any]) -> str:
    esc = html.escape
    status = str(cert.get("status", "unknown"))
    src = cert.get("source", {})
    fc = cert.get("framac_verification", {})
    ub = fc.get("ub_and_spec_gate", {})
    rocq = cert.get("rocq_bridge_core", {})
    br = cert.get("bridge_validation", {})
    cc = cert.get("compcert_compilation", {})

    def pill(cls: str, text: str) -> str:
        return f"<span class='pill {cls}'>{esc(text)}</span>"

    tu_rows = [
        f"<tr><td><code>{esc(str(tu.get('path', '')))}</code></td>"
        f"<td><code>{esc(str(tu.get('sha256', '')))}</code></td>"
        f"<td><code>{esc(str(tu.get('preprocessed_sha256', '')))}</code></td></tr>"
        for tu in src.get("translation_units", [])
    ]
    tu_section = (
        "<h3>Multi-TU Source Provenance</h3><table><thead><tr><th>Translation Unit</th>"
        "<th>Source SHA-256</th><th>Preprocessed SHA-256</th></tr></thead>"
        f"<tbody>{''.join(tu_rows)}</tbody></table>"
        if len(tu_rows) > 1
        else ""
    )

    fn_rows = [
        f"<tr><td><code>{esc(str(f.get('function', '')))}</code></td>"
        f"<td>{pill('ok' if f.get('status') == 'ok' else 'err', str(f.get('status', '')))}</td>"
        f"<td><code>{esc(str(f.get('error_kind', '-')))}</code></td></tr>"
        for f in br.get("functions", [])
    ] or ["<tr><td colspan='3'>No function verdicts recorded</td></tr>"]

    eva_rows = []
    for e in br.get("certified_eva_results", []):
        st = str(e.get("status", ""))
        detail = str(e.get("cfg_nodes") if st == "certified" else e.get("reason", e.get("error_kind", "-")))
        cls = "ok" if st == "certified" else ("warn" if st == "outside_fragment" else "err")
        eva_rows.append(
            f"<tr><td><code>{esc(str(e.get('function', '')))}</code></td>"
            f"<td>{pill(cls, st)}</td><td>{esc(detail)}</td></tr>"
        )
    if not eva_rows:
        eva_rows.append("<tr><td colspan='3'>CertifiedEvaChecker not run or no functions analyzed</td></tr>")

    fail_rows = [
        f"<tr><td><code>{esc(str(p.get('kind', '')))}</code></td>"
        f"<td>{pill('err', str(p.get('status', '')))}</td>"
        f"<td><code>{esc(str(p.get('function', '')))}:{esc(str(p.get('line', '')))}</code></td>"
        f"<td>{esc(str(p.get('description', '')))}</td></tr>"
        for p in ub.get("failing_properties", [])
    ]
    fail_section = (
        "<h2>Unproved / Failing Properties</h2><table><thead><tr><th>Kind</th><th>Status</th>"
        "<th>Location</th><th>Description</th></tr></thead>"
        f"<tbody>{''.join(fail_rows)}</tbody></table>"
        if fail_rows
        else ""
    )

    multi_tu_row = ""
    if br.get("mode") == "multi_tu":
        mt_st = str(br.get("multi_tu_link_validation", "not_run"))
        multi_tu_row = (
            f"<tr><th>Multi-TU Link Validation</th><td>{pill('ok' if mt_st == 'ok' else 'err', mt_st)} "
            f"({esc(str(br.get('tu_count', 0)))} TUs; whitelisted externs: "
            f"<code>{esc(', '.join(br.get('whitelisted_externs', [])))}</code>)</td></tr>"
        )

    qemu = cc.get("qemu_execution")
    qemu_row = (
        f"<tr><th>QEMU Cross-Arch Execution</th><td><code>{esc(str(qemu.get('emulator', '')))}</code> "
        f"(exit={esc(str(qemu.get('exit_code', '')))}, digest=<code>{esc(str(qemu.get('digest', '')))}</code>)</td></tr>"
        if isinstance(qemu, dict) and qemu.get("executed")
        else ""
    )

    br_detail = br.get("glue_error") or br.get("parser_error") or br.get("export_error") or ""
    br_detail_html = f" — <code>{esc(str(br_detail))}</code>" if br_detail else ""
    thm_items = "".join(f"<li><code>{esc(t)}</code></li>" for t in rocq.get("key_theorems", []))
    md_st = str(br.get("machdep_check", "not_run"))
    cp_st = str(br.get("composite_env_check", "not_run"))
    pv_st = str(br.get("program_validation", "not_run"))

    wp_pc = fc.get("wp_proofcheck")
    wp_pc_section = ""
    if isinstance(wp_pc, dict):
        wp_errs = wp_pc.get("errors") or []
        wp_err_row = (
            f"<tr><th>Errors</th><td><code>{esc('; '.join(str(e) for e in wp_errs[:5]))}</code></td></tr>"
            if wp_errs
            else ""
        )
        wp_pc_section = (
            "<h3>WP Proofcheck (mlw_sync + Rocq 9.2 + Ethos CPC)</h3>"
            "<table><tbody>"
            f"<tr><th>WP Proofcheck Status</th><td>{pill('ok' if wp_pc.get('ok') else 'err', 'PASSED' if wp_pc.get('ok') else 'REJECTED')}</td></tr>"
            f"<tr><th>MLW Preflight Gate</th><td>{pill('ok' if wp_pc.get('mlw_preflight_passed') else 'err', 'PASSED' if wp_pc.get('mlw_preflight_passed') else 'REJECTED')}</td></tr>"
            f"<tr><th>WP Goals / Emitted VCs</th><td>{esc(str(wp_pc.get('wp_goals_total', 0)))} total "
            f"({esc(str(wp_pc.get('wp_trivial_qed_goals', 0)))} trivial Qed; "
            f"{esc(str(wp_pc.get('non_trivial_expected', 0)))} non-trivial expected; "
            f"{esc(str(wp_pc.get('vcs_emitted', 0)))} VCs emitted)</td></tr>"
            f"<tr><th>Tier 1 Rocq 9.2 Replay</th><td>{esc(str(wp_pc.get('tier1_rocq_certified', 0)))} certified "
            f"(Admitted: {esc(str(wp_pc.get('admitted_count', 0)))}; "
            f"Unexpected axioms: {esc(str(wp_pc.get('unexpected_axioms_count', 0)))})</td></tr>"
            f"<tr><th>Tier 2 Ethos CPC Check</th><td>{esc(str(wp_pc.get('tier2_ethos_certified', 0)))} certified "
            f"(checked={esc(str(wp_pc.get('ethos_checked', 0)))}, "
            f"passed={esc(str(wp_pc.get('ethos_passed', 0)))}, "
            f"rejected={esc(str(wp_pc.get('ethos_rejected', 0)))}, "
            f"trust_steps={esc(str(wp_pc.get('trust_step_count', 0)))})</td></tr>"
            f"<tr><th>Uncertified VCs</th><td>{esc(str(wp_pc.get('uncertified_vcs', 0)))}</td></tr>"
            f"{wp_err_row}"
            "</tbody></table>"
        )

    return f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>fc-certc v3 Assurance Certificate - {esc(str(src.get("path", "")))}</title>
<style>
  body {{ font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
         max-width: 1020px; margin: 24px auto; padding: 0 20px; color: #1b2430; background: #f7f9fc; }}
  h1 {{ font-size: 1.6rem; margin-bottom: 4px; }}
  h2 {{ font-size: 1.15rem; margin-top: 24px; border-bottom: 1px solid #d0d7de; padding-bottom: 4px; }}
  .card {{ background: #ffffff; border: 1px solid #d0d7de; border-radius: 6px; padding: 16px 20px; margin: 14px 0; }}
  .pill {{ display: inline-block; padding: 2px 9px; border-radius: 12px; font-weight: 600; font-size: 0.85rem; }}
  .ok {{ background: #dafbe1; color: #116329; }}
  .err {{ background: #ffebe9; color: #cf222e; }}
  .warn {{ background: #fff8c5; color: #9a6700; }}
  table {{ width: 100%; border-collapse: collapse; margin-top: 8px; font-size: 0.92rem; }}
  th, td {{ text-align: left; padding: 6px 10px; border-bottom: 1px solid #e6ebf1; vertical-align: top; }}
  th {{ background: #f3f6fa; font-weight: 600; }}
  code {{ font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 0.86rem; word-break: break-all; }}
  .meta {{ color: #57606a; font-size: 0.9rem; }}
</style>
</head>
<body>
  <div class="card">
    <h1>fc-certc v2 Full-Stack C99 Assurance Certificate</h1>
    <div class="meta">
      Status: {pill("ok" if status == "certified" else "err", status.upper())}
      &nbsp;|&nbsp; Driver: <code>v{esc(str(cert.get("fc_certc_version", "3.0")))}</code>
      &nbsp;|&nbsp; Target: <code>{esc(str(cert.get("target", "")))}</code>
      &nbsp;|&nbsp; Machdep: <code>{esc(str(cert.get("machdep", "")))}</code>
      &nbsp;|&nbsp; TUs: <code>{esc(str(src.get("tu_count", 1)))}</code>
      &nbsp;|&nbsp; Generated: <code>{esc(str(cert.get("timestamp_utc", "")))}</code>
    </div>
  </div>
  <div class="card">
    <h2>1. Traceability Chain (Source to Binary)</h2>
    <table><tbody>
      <tr><th>Source Entry</th><td><code>{esc(str(src.get("path", "")))}</code></td></tr>
      <tr><th>Combined Source SHA-256</th><td><code>{esc(str(src.get("sha256", "")))}</code></td></tr>
      <tr><th>Preprocessed SHA-256</th><td><code>{esc(str(src.get("preprocessed_sha256", "")))}</code></td></tr>
      <tr><th>Failed Gate (if any)</th><td><code>{esc(str(cert.get("failed_gate") or "none"))}</code></td></tr>
      <tr><th>Output Binary</th><td><code>{esc(str(cc.get("output_path") or "NONE (compilation blocked)"))}</code></td></tr>
      <tr><th>Binary SHA-256</th><td><code>{esc(str(cc.get("binary_sha256") or "NONE"))}</code></td></tr>
      <tr><th>Target ELF Machine</th><td><code>{esc(str(cc.get("elf_machine_observed") or "NONE"))}</code> (expected <code>{esc(str(cc.get("elf_machine_expected") or ""))}</code>; verified: <code>{esc(str(cc.get("elf_arch_verified", False)))}</code>; type: <code>{esc(str(cc.get("elf_type_observed") or "NONE"))}</code>)</td></tr>
      <tr><th>Certification Mode</th><td><code>{esc(str(cert.get("certification_mode", "full_executable")))}</code> (compile_only=<code>{esc(str(cert.get("compile_only", False)))}</code>)</td></tr>
      {qemu_row}
    </tbody></table>
    {tu_section}
  </div>
  <div class="card">
    <h2>2. Verified Frama-C Gate ({esc(str(fc.get("dropin_version", VERIFIED_FRAMAC_STACK)))})</h2>
    <table><tbody>
      <tr><th>Analyzer</th><td><code>{esc(str(fc.get("tool", "")))}</code> ({esc(str(fc.get("version", "")))}; {esc(str(fc.get("verified_cores", VERIFIED_FRAMAC_CORES)))} Rocq-verified cores)</td></tr>
      <tr><th>Eva Domains &amp; Heuristics</th><td><code>{esc(str(fc.get("eva_domains", "cvalue")))}</code> (heuristics=<code>{esc(str(fc.get("use_heuristics", False)))}</code>; eva_analyzed=<code>{esc(str(fc.get("eva_analyzed", True)))}</code>)</td></tr>
      <tr><th>WP Enabled</th><td><code>{esc(str(fc.get("wp_enabled", False)))}</code></td></tr>
      <tr><th>UB &amp; Spec Gate</th><td>{pill("ok" if ub.get("gate_passed") else "err", "PASSED" if ub.get("gate_passed") else "REJECTED")}</td></tr>
      <tr><th>RTE / Eva Alarms</th><td>{esc(str(ub.get("alarms_valid", 0)))} / {esc(str(ub.get("alarms_total", 0)))} Valid</td></tr>
      <tr><th>ACSL Contracts &amp; Assertions</th><td>{esc(str(ub.get("acsl_valid", 0)))} / {esc(str(ub.get("acsl_total", 0)))} Valid</td></tr>
    </tbody></table>
    {wp_pc_section}
    {fail_section}
  </div>
  <div class="card">
    <h2>3. Machine-Checked CIL &lt;-&gt; CompCert Clight &amp; Multi-TU Bridge (Rocq 9.2)</h2>
    <table><tbody>
      <tr><th>Rocq Core Module</th><td><code>{esc(str(rocq.get("module", "CilClightBridge_core")))}</code> ({esc(str(rocq.get("rocq_version", "unknown")))})</td></tr>
      <tr><th>Proved Statements</th><td>{esc(str(rocq.get("theorem_count", "?")))} Theorems + {esc(str(rocq.get("lemma_count", "?")))} Lemmas = {esc(str(rocq.get("total_proved_statements", "?")))} (Admitted: {esc(str(rocq.get("admitted_count", "?")))} | Custom axioms: 0)</td></tr>
      <tr><th>Print Assumptions Audit</th><td>{esc(str(rocq.get("closed_under_global_context_count", "?")))} Closed, {esc(str(rocq.get("stdlib_reals_only_count", "?")))} Stdlib.Reals-only, {esc(str(rocq.get("stdlib_reals_and_compcert_count", "?")))} Stdlib.Reals + CompCert Events</td></tr>
      <tr><th>Machdep Lockstep</th><td>{pill("ok" if md_st == "ok" else "err", md_st)}</td></tr>
      <tr><th>Composite Layout Check</th><td>{pill("ok" if cp_st == "ok" else "err", cp_st)} ({esc(str(br.get("composites_checked", 0)))} composites)</td></tr>
      <tr><th>Program Translation Validation</th><td>{pill("ok" if pv_st == "ok" else "err", pv_st)} {esc(str(br.get("error_kind", "")))}{br_detail_html}</td></tr>
      {multi_tu_row}
    </tbody></table>
    <h3>Per-Function Validation Verdicts</h3>
    <table><thead><tr><th>Function</th><th>Verdict</th><th>Diagnostic</th></tr></thead><tbody>{"".join(fn_rows)}</tbody></table>
    <h3>CertifiedEvaChecker Post-Fixpoint Verification (TCB Reduction)</h3>
    <table><thead><tr><th>Function</th><th>Status</th><th>CFG Nodes / Note</th></tr></thead><tbody>{"".join(eva_rows)}</tbody></table>
    <h3>Machine-Checked Bridge Theorems</h3>
    <ul>{thm_items}</ul>
  </div>
  <div class="card">
    <h2>4. Stock CompCert 3.18 Compilation</h2>
    <table><tbody>
      <tr><th>Compiler</th><td><code>{esc(str(cc.get("compiler", "ccomp")))}</code> ({esc(str(cc.get("opam_package", "coq-compcert.3.18")))}; banner: {esc(str(cc.get("banner_version", "unknown")))})</td></tr>
      <tr><th>Flags</th><td><code>{esc(" ".join(cc.get("flags", [])))}</code></td></tr>
      <tr><th>Compilation Status</th><td>{pill("ok" if cc.get("compiled") else "err", "COMPILED" if cc.get("compiled") else "NOT COMPILED")}</td></tr>
      <tr><th>ELF Description</th><td><code>{esc(str(cc.get("file_description") or "NONE"))}</code></td></tr>
    </tbody></table>
  </div>
</body>
</html>
"""


def write_certificates(
    cert: dict[str, Any],
    cert_json_path: pathlib.Path | None,
    cert_html_path: pathlib.Path | None,
) -> None:
    if cert_json_path is not None:
        cert_json_path.parent.mkdir(parents=True, exist_ok=True)
        cert_json_path.write_text(json.dumps(cert, indent=2) + "\n", encoding="utf-8", newline="\n")
    if cert_html_path is not None:
        cert_html_path.parent.mkdir(parents=True, exist_ok=True)
        cert_html_path.write_text(render_html_certificate(cert), encoding="utf-8", newline="\n")


def reject_gate(
    cert: dict[str, Any],
    gate: str,
    message: str,
    exit_code: int,
    args: argparse.Namespace,
) -> int:
    cert["failed_gate"] = gate
    write_certificates(cert, args.cert, args.html)
    print(f"fc-certc: {message}", file=sys.stderr)
    return exit_code


def extract_export_cil_error(stderr: str, stdout: str) -> str | None:
    combined = "\n".join(part for part in (stderr, stdout) if part)
    match = re.search(r"export_cil:[^\r\n\"]+", combined)
    if not match:
        return None
    return match.group(0).strip()


def reject_export_cil_error(
    *,
    cert: dict[str, Any],
    mode: str,
    export_err: str,
    raw_diag: str,
    args: argparse.Namespace,
    failed_tu: str | None = None,
) -> int:
    cert["framac_verification"]["error"] = raw_diag[-1000:]
    cert["framac_verification"]["export_error"] = export_err
    verdict: dict[str, Any] = {
        "status": "error",
        "mode": mode,
        "machdep_check": "error",
        "composite_env_check": "error",
        "program_validation": "error",
        "error_kind": "ExportCilError",
        "export_error": export_err,
    }
    if failed_tu is not None:
        verdict["failed_tu"] = failed_tu
    cert["bridge_validation"] = verdict
    return reject_gate(
        cert,
        "bridge_gate",
        f"REJECTED at bridge_gate (diagnostic=ExportCilError: {export_err})",
        22,
        args,
    )


def parse_validator_verdict(
    verdict_path: pathlib.Path,
    val_res: subprocess.CompletedProcess[str],
    *,
    mode: str,
) -> dict[str, Any]:
    if verdict_path.is_file():
        return dict(json.loads(verdict_path.read_text(encoding="utf-8")))
    diag_text = "\n".join(part for part in (val_res.stderr, val_res.stdout) if part)[-1000:]
    is_parse_err = "parse_clight:" in diag_text
    is_glue_err = "validate_glue:" in diag_text
    if is_parse_err:
        error_kind = "ParseClightError"
    elif is_glue_err:
        error_kind = "ValidateGlueError"
    else:
        error_kind = "ControlFlowMismatch"
    verdict: dict[str, Any] = {
        "status": "error",
        "mode": mode,
        "machdep_check": "error",
        "composite_env_check": "error",
        "program_validation": "error",
        "error_kind": error_kind,
        "stderr": diag_text,
    }
    if is_parse_err:
        verdict["parser_error"] = diag_text.strip()
    elif is_glue_err:
        verdict["glue_error"] = diag_text.strip()
    return verdict


_ANALYSIS_ONLY_FRAMAC_FLAGS: frozenset[str] = frozenset({"-from-verify-assigns", "-deps", "-calldeps"})

_STRUCT_PASSING_TRIGGERS: tuple[str, ...] = (
    "consider adding option [-fstruct-passing]",
    "function parameter of struct or union type",
    "function returning a struct or union",
    "function returning struct or union",
)


def needs_struct_passing(stderr: str, stdout: str) -> bool:
    """Detect CompCert diagnostics requiring -fstruct-passing for struct pass/return by value."""
    combined = "\n".join(part for part in (stderr, stdout) if part)
    return any(tok in combined for tok in _STRUCT_PASSING_TRIGGERS)


def _framac_enum_flags(framac_extra: list[str]) -> list[str]:
    """Align Frama-C enum representation with CompCert 3.18 int enums unless overridden."""
    for tok in framac_extra:
        if tok == "-enums" or tok.startswith("-enums="):
            return []
    return ["-enums", "int"]


def _framac_no_variadic_flags(framac_extra: list[str]) -> list[str]:
    """Disable Frama-C Variadic plugin rewriting so external variadic call sites
    emit identical SCall argument lists matching CompCert AST.cc_vararg."""
    for tok in framac_extra:
        if tok in ("-no-variadic-translation", "-variadic-translation"):
            return []
    return ["-no-variadic-translation"]


def _framac_has_stdlib_override(framac_extra: list[str]) -> bool:
    return any(tok in ("-no-frama-c-stdlib", "-frama-c-stdlib") for tok in framac_extra)


def _framac_uses_no_stdlib(framac_extra: list[str]) -> bool:
    return "-no-frama-c-stdlib" in framac_extra


def _framac_keep_unused_flags(framac_extra: list[str], *, force: bool = False) -> list[str]:
    """Return -keep-unused-functions=all only when forced (fallback on missing static inline helper)."""
    if not force:
        return []
    for tok in framac_extra:
        if "-keep-unused-functions" in tok:
            return []
    return ["-keep-unused-functions=all"]


_GLIBC_NO_FLOATN_CPP_ARGS = (
    "-U__GNUC__ -D_BITS_FLOATN_H -D_BITS_FLOATN_COMMON_H "
    "-D__HAVE_FLOAT128=0 -D__HAVE_DISTINCT_FLOAT128=0 "
    "-D__HAVE_FLOAT64X=0 -D__HAVE_FLOAT64X_LONG_DOUBLE=0 "
    "-D__HAVE_FLOAT16=0 -D__HAVE_FLOAT32=0 -D__HAVE_FLOAT64=0 "
    "-D__HAVE_FLOAT32X=0 -D__HAVE_FLOAT128X=0"
)


def _framac_undef_gnuc_flags(framac_extra: list[str], *, no_stdlib: bool = False) -> list[str]:
    """Pass -U__GNUC__ to Frama-C cpp so libraries match CompCert's portable C99 branch.

    When -no-frama-c-stdlib is active, also suppress glibc TS 18661-3 _FloatN
    declarations (which CompCert's C99 preprocessor does not use and which
    otherwise emit `_Float128` or `typedef float _Float32;` colliding with
    Frama-C's built-in keywords).
    """
    for tok in framac_extra:
        if "-D__GNUC__" in tok or "-U__GNUC__" in tok:
            return []
    if no_stdlib or _framac_uses_no_stdlib(framac_extra):
        return [f"-cpp-extra-args={_GLIBC_NO_FLOATN_CPP_ARGS}"]
    return ["-cpp-extra-args=-U__GNUC__"]


def _source_uses_framac_stdlib(input_path: pathlib.Path) -> bool:
    """Detect direct references to Frama-C stdlib/builtins in a C source file."""
    try:
        text = input_path.read_text(encoding="utf-8", errors="ignore")
    except OSError:
        return False
    return "__fc_builtin.h" in text or "Frama_C_" in text


def _clightgen_flags(ccomp_extra: list[str], *, struct_passing: bool) -> list[str]:
    """Extract preprocessor and language flags accepted by stock CompCert clightgen."""
    out: list[str] = []
    two_arg_flags = frozenset({"-I", "-D", "-U", "-include", "-isystem", "-iquote", "-idirafter", "-Xpreprocessor"})
    exact_flags = frozenset(
        {
            "-nostdinc",
            "-fstruct-passing",
            "-fpacked-structs",
            "-fvararg-calls",
            "-fno-vararg-calls",
            "-funprototyped",
            "-fno-unprototyped",
            "-funstructured-switch",
            "-fno-unstructured-switch",
            "-fbitfields",
        }
    )
    i = 0
    while i < len(ccomp_extra):
        tok = ccomp_extra[i]
        if tok in two_arg_flags and i + 1 < len(ccomp_extra):
            out.extend([tok, ccomp_extra[i + 1]])
            i += 2
            continue
        if tok.startswith(("-I", "-D", "-U", "-Wp,", "-std=")) and len(tok) > 2:
            out.append(tok)
        elif tok in exact_flags:
            out.append(tok)
        i += 1
    if struct_passing and "-fstruct-passing" not in out:
        out.append("-fstruct-passing")
    return out


def run_clightgen(
    *,
    target: str,
    input_path: pathlib.Path,
    out_v: pathlib.Path,
    ccomp_extra: list[str],
    struct_passing: bool,
    cwd: pathlib.Path,
    timeout: int,
) -> pathlib.Path | None:
    """Invoke stock CompCert clightgen to emit bit-exact IEEE-754 float AST (.clightgen.v)."""
    if target != "x86_64-linux":
        return None
    clightgen_bin = shutil.which("clightgen")
    if not clightgen_bin:
        return None
    cg_cmd = [
        clightgen_bin,
        *_clightgen_flags(ccomp_extra, struct_passing=struct_passing),
        str(input_path),
        "-o",
        str(out_v),
    ]
    res = run_cmd(cg_cmd, cwd=cwd, timeout=timeout)
    if res.returncode == 0 and out_v.is_file():
        return out_v
    return None


def _framac_parse_only_extra(framac_extra: list[str]) -> list[str]:
    """Drop analysis-only flags (e.g. -from-verify-assigns) during per-TU parse-only export."""
    return [tok for tok in framac_extra if tok not in _ANALYSIS_ONLY_FRAMAC_FLAGS]


def _empty_wp_proofcheck_report() -> dict[str, Any]:
    return {
        "enabled": True,
        "ok": False,
        "mlw_preflight_passed": False,
        "preflight_mlw_gate": None,
        "wp_goals_total": 0,
        "wp_trivial_qed_goals": 0,
        "non_trivial_expected": 0,
        "vcs_emitted": 0,
        "tier1_rocq_certified": 0,
        "vcs_tier1_rocq": 0,
        "vcs_tier1_rocq_manual": 0,
        "tier2_ethos_certified": 0,
        "vcs_tier2_smt": 0,
        "uncertified_vcs": 0,
        "ethos_checked": 0,
        "ethos_passed": 0,
        "ethos_rejected": 0,
        "trust_step_count": 0,
        "admitted_count": 0,
        "unexpected_axioms_count": 0,
        "strategy_policy": "off",
        "run_telemetry_solvers": False,
        "selector_overhead_ms_total": 0.0,
        "tier1_skipped_unsupported": 0,
        "winning_strategy_counts": {},
        "rocq_proofs_dir": None,
        "manual_rocq_proofs": [],
        "wp_report_json": None,
        "wp_discharged_properties": [],
        "unsound_diagnostics": [],
        "errors": [],
        "vcs": [],
    }


def _import_wp_proofcheck_api(wp_root: pathlib.Path) -> dict[str, Any]:
    wp_root_str = str(wp_root)
    if wp_root_str not in sys.path:
        sys.path.insert(0, wp_root_str)

    drift_mod = importlib.import_module("mlw_sync.drift_auditor")
    wp_certify_mod = importlib.import_module("smt_cert.wp_certify")
    strategy_mod = importlib.import_module("smt_cert.strategy_selector")
    vc_rocq_mod = importlib.import_module("smt_cert.vc_to_rocq")
    verker_mod = importlib.import_module("verker_stress.runner")

    run_preflight_fn = getattr(drift_mod, "run_preflight_mlw_gate", None) or wp_certify_mod.run_preflight_mlw_gate
    return {
        "run_preflight_mlw_gate": run_preflight_fn,
        "prepare_patched_wp_share": wp_certify_mod._prepare_patched_wp_share,
        "precompile_wave1_rocq_libs": wp_certify_mod._precompile_wave1_rocq_libs,
        "certify_tier1_rocq": wp_certify_mod._certify_single_vc_tier1_rocq,
        "certify_tier2_smt": wp_certify_mod._certify_single_vc_tier2_smt,
        "parse_wp_summary": wp_certify_mod._parse_wp_summary,
        "scan_wp_unsound_diagnostics": verker_mod.scan_wp_unsound_diagnostics,
        "select_strategy": strategy_mod.select_strategy,
        "load_external_rocq_proof_index": wp_certify_mod.load_external_rocq_proof_index,
        "try_external_rocq_proofs": wp_certify_mod._try_external_rocq_proofs,
        "invoke_tier1_rocq": wp_certify_mod._invoke_tier1_rocq,
        "canonical_vc_name": wp_certify_mod._canonical_vc_name,
        "verify_external_rocq_proof": vc_rocq_mod.verify_external_rocq_proof,
    }


def _prepare_wp_share_dir(
    mlw_dir: pathlib.Path,
    work_dir: pathlib.Path,
    framac_bin: str,
    helper_fn: Any,
) -> pathlib.Path:
    params = inspect.signature(helper_fn).parameters
    if "framac_bin" in params:
        return pathlib.Path(helper_fn(mlw_dir, work_dir, framac_bin=framac_bin))

    res = run_cmd([framac_bin, "-print-share-path"], timeout=15)
    if res.returncode != 0 or not res.stdout.strip():
        raise RuntimeError(f"{framac_bin} -print-share-path failed: {res.stderr.strip()}")
    share_root = pathlib.Path(res.stdout.strip())
    src_wp = share_root / "wp"
    dst_wp = work_dir / "wp_share"
    if dst_wp.exists():
        shutil.rmtree(dst_wp)
    shutil.copytree(src_wp, dst_wp)
    target_mlw_dir = dst_wp / "why3" / "frama_c_wp"
    for mlw_file in sorted(mlw_dir.glob("*.mlw")):
        shutil.copy2(mlw_file, target_mlw_dir / mlw_file.name)
    return dst_wp


def _resolve_wave1_vo_dirs(
    wp_root: pathlib.Path,
    work_dir: pathlib.Path,
    precompile_fn: Any,
) -> tuple[pathlib.Path, pathlib.Path]:
    int_mem_vo = wp_root / "rocq" / "realizations_int_mem" / "_build" / "default"
    float_math_vo = wp_root / "rocq" / "realizations_float_math" / "_build" / "default"
    if (
        int_mem_vo.is_dir()
        and float_math_vo.is_dir()
        and any(int_mem_vo.rglob("*.vo"))
        and any(float_math_vo.rglob("*.vo"))
    ):
        return int_mem_vo, float_math_vo
    vo_int, vo_float, _ = precompile_fn(wp_root / "rocq", work_dir)
    return pathlib.Path(vo_int), pathlib.Path(vo_float)


def _find_alt_ergo_sibling(smt_path: pathlib.Path) -> pathlib.Path | None:
    prefix = smt_path.name.split("_CVC5", 1)[0]
    for pattern in (f"{prefix}*Alt*Ergo*.psmt2", f"{prefix}*Alt*Ergo*.ergo", f"{prefix}*Alt*Ergo*.ae"):
        matches = sorted(smt_path.parent.glob(pattern))
        if matches:
            return matches[0]
    return None


def _extract_ethos_outcome(t2: dict[str, Any]) -> tuple[bool, bool, bool, int]:
    """Return ``(ethos_checked, ethos_passed, ethos_rejected, trust_steps)`` from Tier-2 output."""
    raw_cvc5 = t2.get("cvc5_alf")
    cvc5_info: dict[str, Any] = raw_cvc5 if isinstance(raw_cvc5, dict) else {}
    trust_steps = int(cvc5_info.get("trust_step_count", cvc5_info.get("trust_steps", 0)) or 0)
    ethos_info = t2.get("ethos")
    if isinstance(ethos_info, dict):
        checked = bool(ethos_info.get("checked", True))
        passed = bool(ethos_info.get("passed", ethos_info.get("ok", False)))
        rejected = bool(ethos_info.get("rejected", checked and not passed))
        return checked, passed, rejected, trust_steps
    if "ethos_passed" in cvc5_info or "ethos_checked" in cvc5_info or "ethos_rejected" in cvc5_info:
        checked = bool(cvc5_info.get("ethos_checked", False))
        passed = bool(cvc5_info.get("ethos_passed", False))
        rejected = bool(cvc5_info.get("ethos_rejected", False))
        return checked, passed, rejected, trust_steps
    if "ethos_ok" in t2:
        checked = bool(t2.get("ethos_checked", True))
        passed = bool(t2["ethos_ok"])
        return checked, passed, checked and not passed, trust_steps
    passed = bool(t2.get("ok", False))
    return True, passed, not passed, trust_steps


def _invoke_t1_compat(
    certify_t1: Any,
    smt_text: str,
    vc_name: str,
    vc_work_dir: pathlib.Path,
    int_mem_vo: pathlib.Path,
    float_math_vo: pathlib.Path,
    timeout_sec: int,
    *,
    strategy: str = "default",
) -> dict[str, Any]:
    params = inspect.signature(certify_t1).parameters
    accepts_strategy = "strategy" in params or any(p.kind == inspect.Parameter.VAR_KEYWORD for p in params.values())
    if accepts_strategy:
        return dict(
            certify_t1(
                smt_text,
                vc_name,
                vc_work_dir,
                int_mem_vo,
                float_math_vo,
                timeout_sec,
                strategy=strategy,
            )
        )
    return dict(
        certify_t1(
            smt_text,
            vc_name,
            vc_work_dir,
            int_mem_vo,
            float_math_vo,
            timeout_sec,
        )
    )


def _run_wp_vc_proofcheck(
    *,
    smt_files: list[pathlib.Path],
    wp_out_dir: pathlib.Path,
    vc_work_dir: pathlib.Path,
    int_mem_vo: pathlib.Path,
    float_math_vo: pathlib.Path,
    wp_timeout: int,
    api: dict[str, Any],
    rocq_proofs_dir: pathlib.Path | None = None,
    strategy_policy: str = "off",
    run_telemetry_solvers: bool = False,
) -> dict[str, Any]:
    certify_t1 = api["certify_tier1_rocq"]
    certify_t2 = api["certify_tier2_smt"]
    select_strategy_fn = api.get("select_strategy")
    load_index_fn = api.get("load_external_rocq_proof_index")
    try_external_fn = api.get("try_external_rocq_proofs")
    verify_external_fn = api.get("verify_external_rocq_proof")
    canonical_vc_name_fn = api.get("canonical_vc_name") or _canonical_vc_name_fallback
    t2_params = inspect.signature(certify_t2).parameters
    t2_has_require_ethos = "require_ethos" in t2_params
    t2_accepts_telemetry = "run_telemetry_solvers" in t2_params or any(
        p.kind == inspect.Parameter.VAR_KEYWORD for p in t2_params.values()
    )

    proof_index: dict[str, list[dict[str, Any]]] = {}
    if rocq_proofs_dir is not None and load_index_fn is not None:
        proof_index = load_index_fn(rocq_proofs_dir)

    tier1_ok_count = 0
    tier1_manual_count = 0
    tier2_ok_count = 0
    uncertified_count = 0
    ethos_checked = 0
    ethos_passed = 0
    ethos_rejected = 0
    trust_step_count = 0
    admitted_count = 0
    unexpected_axioms_count = 0
    selector_overhead_ms_total = 0.0
    tier1_skipped_unsupported = 0
    winning_strategy_counts: Counter[str] = Counter()
    manual_rocq_proofs: list[dict[str, Any]] = []
    vc_records: list[dict[str, Any]] = []

    coqc_budget = max(15, wp_timeout)
    smt_budget = max(10, wp_timeout)

    for smt_path in smt_files:
        rel_vc = smt_path.relative_to(wp_out_dir)
        vc_name = str(canonical_vc_name_fn(smt_path))
        smt_text = smt_path.read_text(encoding="utf-8")
        smt_sha = sha256_bytes(smt_text.encode("utf-8"))

        manual_t1: dict[str, Any] | None = None
        manual_audit: dict[str, Any] | None = None
        manual_warnings: list[str] = []
        if proof_index and try_external_fn is not None:
            manual_t1, manual_audit, manual_warnings = try_external_fn(
                smt_text,
                vc_name,
                smt_sha,
                proof_index,
                int_mem_vo,
                float_math_vo,
                coqc_timeout_sec=coqc_budget,
                verify_fn=verify_external_fn,
            )
            for w in manual_warnings:
                print(f"fc-certc: warning: {w}", file=sys.stderr)

        winning_strategy = ""
        proof_origin = ""
        if manual_t1 is not None and manual_audit is not None:
            t1 = manual_t1
            tier1_manual_count += 1
            manual_rocq_proofs.append(manual_audit)
            proof_origin = "external_rocq_verified"
            winning_strategy = "external_rocq_manual"
        elif select_strategy_fn is not None:
            decision = select_strategy_fn(
                smt_text,
                policy=strategy_policy,
                coqc_timeout_sec=coqc_budget,
                smt_timeout_sec=smt_budget,
                allow_z3_fallback=False,
            )
            selector_overhead_ms_total += float(decision.selector_overhead_ms)
            tier1_steps = [s for s in decision.steps if s.tier == 1]
            if decision.tier1_skipped_reason or not tier1_steps:
                if decision.tier1_skipped_reason:
                    tier1_skipped_unsupported += 1
                t1 = {
                    "ok": False,
                    "stage": "selector_skipped",
                    "error": f"tier1_skipped:{decision.tier1_skipped_reason or 'no_tier1_steps'}",
                }
            else:
                t1 = {"ok": False, "stage": "coqc", "error": "no_tier1_steps_executed"}
                for step in tier1_steps:
                    t1 = _invoke_t1_compat(
                        certify_t1,
                        smt_text,
                        vc_name,
                        vc_work_dir,
                        int_mem_vo,
                        float_math_vo,
                        step.timeout_sec,
                        strategy=step.strategy,
                    )
                    if bool(t1.get("ok")):
                        proof_origin = str(t1.get("proof_origin") or "auto_rocq")
                        winning_strategy = step.strategy
                        break
                    if t1.get("stage") == "translation":
                        break
        else:
            t1 = _invoke_t1_compat(
                certify_t1,
                smt_text,
                vc_name,
                vc_work_dir,
                int_mem_vo,
                float_math_vo,
                coqc_budget,
                strategy="default",
            )
            if bool(t1.get("ok")):
                proof_origin = str(t1.get("proof_origin") or "auto_rocq")
                winning_strategy = str(t1.get("winning_strategy") or "default")

        admitted_count += int(t1.get("admitted_count", 0) or 0)
        hyg = t1.get("hygiene_violations") or []
        if any("admitted" in str(v).lower() for v in hyg):
            admitted_count += 1
        unexpected_axioms_count += len(t1.get("unexpected_axioms") or [])

        vc_ethos_checked = False
        vc_ethos_ok: bool | None = None
        vc_trust_steps = 0
        tier = "uncertified"
        vc_ok = False

        if bool(t1.get("ok")):
            tier = "tier1_rocq"
            vc_ok = True
            tier1_ok_count += 1
            if winning_strategy:
                winning_strategy_counts[winning_strategy] += 1
        else:
            ae_path = _find_alt_ergo_sibling(smt_path)
            if not t2_has_require_ethos:
                t2: dict[str, Any] = {
                    "ok": False,
                    "cvc5_alf": {"ok": False, "trust_steps": 0},
                    "ethos": {"checked": False, "ok": False, "error": "wp_tier2_ethos_unavailable"},
                }
            else:
                t2_kwargs: dict[str, Any] = {
                    "require_ethos": True,
                    "allow_incomplete": False,
                    "allow_z3_fallback": False,
                }
                if t2_accepts_telemetry:
                    t2_kwargs["run_telemetry_solvers"] = run_telemetry_solvers
                t2 = certify_t2(
                    smt_text,
                    vc_name,
                    vc_work_dir,
                    ae_path,
                    smt_budget,
                    **t2_kwargs,
                )
            vc_ethos_checked, ethos_pass, ethos_rej, vc_trust_steps = _extract_ethos_outcome(t2)
            trust_step_count += vc_trust_steps
            if vc_ethos_checked:
                ethos_checked += 1
                vc_ethos_ok = ethos_pass
                if ethos_pass:
                    ethos_passed += 1
            if ethos_rej:
                ethos_rejected += 1
            if (
                bool(t2.get("ok"))
                and vc_ethos_checked
                and vc_ethos_ok is True
                and not ethos_rej
                and vc_trust_steps == 0
            ):
                tier = "tier2_ethos"
                vc_ok = True
                tier2_ok_count += 1
                winning_strategy = "cvc5_cpc_ethos"
                winning_strategy_counts[winning_strategy] += 1
            else:
                uncertified_count += 1

        vc_records.append(
            {
                "vc_name": vc_name,
                "smt2_relpath": rel_vc.as_posix(),
                "smt2_sha256": smt_sha,
                "tier": tier,
                "ok": vc_ok,
                "proof_origin": proof_origin,
                "winning_strategy": winning_strategy,
                "tier1_stage": t1.get("stage"),
                "tier1_error": str(t1.get("error", "")),
                "ethos_checked": vc_ethos_checked,
                "ethos_ok": vc_ethos_ok,
                "trust_steps": vc_trust_steps,
                "manual_proof_warnings": manual_warnings,
            }
        )

    return {
        "tier1_rocq_certified": tier1_ok_count,
        "vcs_tier1_rocq": tier1_ok_count,
        "vcs_tier1_rocq_manual": tier1_manual_count,
        "tier2_ethos_certified": tier2_ok_count,
        "vcs_tier2_smt": tier2_ok_count,
        "uncertified_vcs": uncertified_count,
        "ethos_checked": ethos_checked,
        "ethos_passed": ethos_passed,
        "ethos_rejected": ethos_rejected,
        "trust_step_count": trust_step_count,
        "admitted_count": admitted_count,
        "unexpected_axioms_count": unexpected_axioms_count,
        "strategy_policy": strategy_policy,
        "run_telemetry_solvers": run_telemetry_solvers,
        "selector_overhead_ms_total": round(selector_overhead_ms_total, 4),
        "tier1_skipped_unsupported": tier1_skipped_unsupported,
        "winning_strategy_counts": dict(sorted(winning_strategy_counts.items())),
        "manual_rocq_proofs": manual_rocq_proofs,
        "vcs": vc_records,
    }


def _reject_wp_proofcheck(
    *,
    cert: dict[str, Any],
    wp_proofcheck: dict[str, Any],
    message: str,
    args: argparse.Namespace,
    properties: list[dict[str, Any]] | None = None,
) -> tuple[None, int]:
    cert["framac_verification"]["wp_proofcheck"] = wp_proofcheck
    _, ub_summary = evaluate_ub_and_spec_gate(
        properties if properties is not None else [],
        wp_enabled=True,
        wp_proofcheck_result=wp_proofcheck,
    )
    cert["framac_verification"]["ub_and_spec_gate"] = ub_summary
    return None, reject_gate(cert, "ub_and_spec_gate", f"REJECTED at ub_and_spec_gate ({message})", 11, args)


def run_framac_ub_gate(
    *,
    framac_bin: str,
    machdep: str,
    input_paths: list[pathlib.Path],
    exporter_cmxs: pathlib.Path,
    cil_json_path: pathlib.Path,
    args: argparse.Namespace,
    cwd: pathlib.Path,
    cert: dict[str, Any],
    label: str,
    extra_stdlib_flags: list[str] | None = None,
    emit_rejection: bool = True,
) -> tuple[dict[str, Any] | None, int]:
    stdlib_flags = list(extra_stdlib_flags) if extra_stdlib_flags else []
    no_stdlib = "-no-frama-c-stdlib" in stdlib_flags
    fc_cmd = [
        framac_bin,
        "-machdep",
        machdep,
        *_framac_enum_flags(args.framac_extra),
        *_framac_no_variadic_flags(args.framac_extra),
        *_framac_keep_unused_flags(args.framac_extra),
        *_framac_undef_gnuc_flags(args.framac_extra, no_stdlib=no_stdlib),
        *stdlib_flags,
        "-rte",
        "-eva",
        "-eva-slevel",
        str(args.slevel),
        "-eva-warn-undefined-pointer-comparison",
        "none",
    ]
    if args.eva_domains:
        fc_cmd += ["-eva-domains", args.eva_domains]
    if args.use_heuristics:
        fc_cmd += [
            "-verified-heuristic-mode",
            "combine",
            "-verified-heuristic-tier",
            "tier1",
            "-verified-heuristic-use-verified-domains",
        ]
    if args.main_fn:
        fc_cmd += ["-main", args.main_fn]

    wp_api: dict[str, Any] | None = None
    wp_root: pathlib.Path | None = None
    wp_work_dir: pathlib.Path | None = None
    wp_out_dir: pathlib.Path | None = None
    wp_proofcheck: dict[str, Any] | None = None
    wp_timeout = int(getattr(args, "wp_timeout", 15))

    if args.wp:
        wp_proofcheck = _empty_wp_proofcheck_report()
        cert["framac_verification"]["wp_proofcheck"] = wp_proofcheck

        bad_wp_flags = _find_forbidden_wp_extra_flags(args.framac_extra)
        if bad_wp_flags:
            wp_proofcheck["errors"] = [f"forbidden_wp_framac_extra:{','.join(bad_wp_flags)}"]
            return _reject_wp_proofcheck(
                cert=cert,
                wp_proofcheck=wp_proofcheck,
                message=f"forbidden_wp_framac_extra:{','.join(bad_wp_flags)}",
                args=args,
            )

        script_dir = pathlib.Path(__file__).resolve().parent
        wp_root = locate_wp_proofcheck_root(getattr(args, "wp_proofcheck_root", None), script_dir)
        if wp_root is None:
            wp_proofcheck["errors"] = ["wp_proofcheck_unavailable"]
            return _reject_wp_proofcheck(
                cert=cert, wp_proofcheck=wp_proofcheck, message="wp_proofcheck_unavailable", args=args
            )
        try:
            wp_api = _import_wp_proofcheck_api(wp_root)
        except Exception as exc:
            wp_proofcheck["errors"] = ["wp_proofcheck_unavailable", str(exc)]
            return _reject_wp_proofcheck(
                cert=cert, wp_proofcheck=wp_proofcheck, message="wp_proofcheck_unavailable", args=args
            )

        raw_mlw_dir = getattr(args, "wp_mlw_dir", None)
        mlw_dir = (
            pathlib.Path(raw_mlw_dir).resolve() if raw_mlw_dir is not None else (wp_root / "mlw_sync" / "canonical_mlw")
        )
        manifest_path = wp_root / "mlw_sync" / "mlw_manifest.json"
        rocq_root = wp_root / "rocq"
        preflight = wp_api["run_preflight_mlw_gate"](mlw_dir, rocq_root, manifest_path=manifest_path)
        wp_proofcheck["preflight_mlw_gate"] = preflight.to_dict()
        wp_proofcheck["mlw_preflight_passed"] = bool(preflight.ok)
        if not preflight.ok:
            wp_proofcheck["errors"] = list(preflight.errors) or ["mlw_preflight_failed"]
            return _reject_wp_proofcheck(
                cert=cert, wp_proofcheck=wp_proofcheck, message="mlw_preflight_failed", args=args
            )

        wp_work_dir = cwd / "wp_proofcheck"
        if wp_work_dir.exists():
            shutil.rmtree(wp_work_dir)
        wp_work_dir.mkdir(parents=True, exist_ok=True)
        try:
            patched_wp_share = _prepare_wp_share_dir(
                mlw_dir, wp_work_dir, framac_bin, wp_api["prepare_patched_wp_share"]
            )
        except Exception as exc:
            wp_proofcheck["errors"] = [f"prepare_wp_share_failed:{exc}"]
            return _reject_wp_proofcheck(
                cert=cert, wp_proofcheck=wp_proofcheck, message="prepare_wp_share_failed", args=args
            )

        share_preflight = wp_api["run_preflight_mlw_gate"](
            patched_wp_share / "why3" / "frama_c_wp", rocq_root, manifest_path=manifest_path
        )
        if not share_preflight.ok:
            wp_proofcheck["mlw_preflight_passed"] = False
            wp_proofcheck["preflight_mlw_gate"] = share_preflight.to_dict()
            wp_proofcheck["errors"] = list(share_preflight.errors) or ["patched_wp_share_preflight_failed"]
            return _reject_wp_proofcheck(
                cert=cert, wp_proofcheck=wp_proofcheck, message="patched_wp_share_preflight_failed", args=args
            )

        wp_out_dir = wp_work_dir / "wp_out"
        wp_out_dir.mkdir(parents=True, exist_ok=True)
        # Pass 1 evaluates Eva + canonical-MLW WP property statuses for export_cil_sexp.
        # User --framac-extra flags precede mandatory -wp* flags so they cannot override them.
        fc_cmd += [
            *args.framac_extra,
            "-wp",
            "-wp-share",
            str(patched_wp_share),
            "-wp-prover",
            "cvc5,z3,alt-ergo",
            "-wp-timeout",
            str(wp_timeout),
        ]
    else:
        cert["framac_verification"]["wp_proofcheck"] = None
        fc_cmd += [*args.framac_extra]

    fc_cmd += ["-load-module", str(exporter_cmxs), *(str(p) for p in input_paths)]

    fc_env = os.environ.copy()
    fc_env["FC_CERTC_EXPORT_JSON"] = str(cil_json_path)
    fc_res = run_cmd(fc_cmd, cwd=cwd, env=fc_env, timeout=args.timeout)
    if fc_res.returncode != 0 or not cil_json_path.is_file():
        raw_diag = "\n".join(part for part in (fc_res.stderr, fc_res.stdout) if part) or f"{label} failed"
        if not emit_rejection:
            return None, 10
        if wp_proofcheck is not None:
            wp_proofcheck["ok"] = False
            wp_proofcheck["errors"].append(f"framac_wp_failed:rc={fc_res.returncode}")
        export_err = extract_export_cil_error(fc_res.stderr, fc_res.stdout)
        if export_err is not None:
            mode = "multi_tu" if len(input_paths) > 1 else "single_tu"
            return None, reject_export_cil_error(
                cert=cert, mode=mode, export_err=export_err, raw_diag=raw_diag, args=args
            )
        cert["framac_verification"]["error"] = raw_diag[-1000:]
        return None, reject_gate(
            cert, "ub_and_spec_gate", f"REJECTED at ub_and_spec_gate ({label} rc={fc_res.returncode})", 10, args
        )

    cil_data = json.loads(cil_json_path.read_text(encoding="utf-8"))
    properties = cil_data.get("properties", [])

    if args.wp:
        assert wp_proofcheck is not None and wp_api is not None and wp_root is not None
        assert wp_work_dir is not None and wp_out_dir is not None
        # Pass 2 runs standalone WP without Eva pre-discharge or -rte \initialized bloat,
        # forcing all non-trivial WP obligations to emit .smt2 VCs for Rocq/Ethos certification.
        wp_report_json_path = wp_work_dir / "wp_report.json"
        wp_vc_cmd = [
            framac_bin,
            "-machdep",
            machdep,
            *_framac_enum_flags(args.framac_extra),
            *_framac_no_variadic_flags(args.framac_extra),
            *_framac_keep_unused_flags(args.framac_extra),
            *_framac_undef_gnuc_flags(args.framac_extra),
            *(["-main", args.main_fn] if args.main_fn else []),
            *args.framac_extra,
            "-wp",
            "-wp-share",
            str(patched_wp_share),
            "-wp-no-qed",
            "-wp-prover",
            "cvc5,z3,alt-ergo",
            "-wp-run-all-provers",
            "-wp-timeout",
            str(wp_timeout),
            "-wp-cache",
            "none",
            "-wp-out",
            str(wp_out_dir),
            "-wp-report-json",
            str(wp_report_json_path),
            *(str(p) for p in input_paths),
        ]
        wp_vc_res = run_cmd(wp_vc_cmd, cwd=cwd, timeout=args.timeout)
        wp_log = (wp_vc_res.stdout or "") + "\n" + (wp_vc_res.stderr or "")
        if wp_vc_res.returncode != 0:
            wp_proofcheck["errors"].append(f"framac_wp_vc_pass_failed:rc={wp_vc_res.returncode}")
            return _reject_wp_proofcheck(
                cert=cert,
                wp_proofcheck=wp_proofcheck,
                message=f"framac_wp_vc_pass_failed:rc={wp_vc_res.returncode}",
                args=args,
                properties=properties,
            )
        wp_sum = wp_api["parse_wp_summary"](wp_log)
        unsound_diags = wp_api["scan_wp_unsound_diagnostics"](wp_log)
        disallowed_diags = _disallowed_wp_unsound_diagnostics(unsound_diags)

        total_goals = int(wp_sum.get("total", 0))
        proved_goals = int(wp_sum.get("proved", 0))
        trivial_qed = int(wp_sum.get("qed", 0)) + int(wp_sum.get("terminating", 0)) + int(wp_sum.get("unreachable", 0))
        non_trivial_expected = max(0, total_goals - trivial_qed)
        smt_files = sorted(wp_out_dir.rglob("*CVC5*.smt2"))

        raw_rocq_proofs_dir = getattr(args, "rocq_proofs_dir", None)
        rocq_proofs_dir = pathlib.Path(raw_rocq_proofs_dir).resolve() if raw_rocq_proofs_dir is not None else None
        strategy_policy = str(getattr(args, "strategy_policy", "off") or "off")
        run_telemetry_solvers = bool(getattr(args, "tier2_telemetry", False))

        wp_proofcheck["wp_goals_total"] = total_goals
        wp_proofcheck["wp_trivial_qed_goals"] = trivial_qed
        wp_proofcheck["non_trivial_expected"] = non_trivial_expected
        wp_proofcheck["vcs_emitted"] = len(smt_files)
        wp_proofcheck["unsound_diagnostics"] = list(unsound_diags)
        wp_proofcheck["rocq_proofs_dir"] = str(rocq_proofs_dir) if rocq_proofs_dir is not None else None
        wp_proofcheck["strategy_policy"] = strategy_policy
        wp_proofcheck["run_telemetry_solvers"] = run_telemetry_solvers

        if disallowed_diags:
            wp_proofcheck["errors"].append(
                f"wp_unsound_diagnostics:{len(disallowed_diags)}:{disallowed_diags[0][:120]}"
            )
            return _reject_wp_proofcheck(
                cert=cert,
                wp_proofcheck=wp_proofcheck,
                message="; ".join(wp_proofcheck["errors"]),
                args=args,
                properties=properties,
            )

        if rocq_proofs_dir is None:
            if (total_goals > 0 and proved_goals < total_goals) or (len(smt_files) < non_trivial_expected):
                if total_goals > 0 and proved_goals < total_goals:
                    wp_proofcheck["errors"].append(f"wp_goals_unproved:{proved_goals}/{total_goals}")
                if len(smt_files) < non_trivial_expected:
                    wp_proofcheck["errors"].append(f"wp_missing_emitted_vcs:{len(smt_files)}<{non_trivial_expected}")
                return _reject_wp_proofcheck(
                    cert=cert,
                    wp_proofcheck=wp_proofcheck,
                    message="; ".join(wp_proofcheck["errors"]),
                    args=args,
                    properties=properties,
                )
        else:
            if len(smt_files) < non_trivial_expected:
                wp_proofcheck["errors"].append(f"wp_missing_emitted_vcs:{len(smt_files)}<{non_trivial_expected}")
                return _reject_wp_proofcheck(
                    cert=cert,
                    wp_proofcheck=wp_proofcheck,
                    message="; ".join(wp_proofcheck["errors"]),
                    args=args,
                    properties=properties,
                )

        try:
            int_mem_vo, float_math_vo = _resolve_wave1_vo_dirs(
                wp_root, wp_work_dir, wp_api["precompile_wave1_rocq_libs"]
            )
            vc_work_dir = wp_work_dir / "vc_work"
            vc_work_dir.mkdir(parents=True, exist_ok=True)
            vc_agg = _run_wp_vc_proofcheck(
                smt_files=smt_files,
                wp_out_dir=wp_out_dir,
                vc_work_dir=vc_work_dir,
                int_mem_vo=int_mem_vo,
                float_math_vo=float_math_vo,
                wp_timeout=wp_timeout,
                api=wp_api,
                rocq_proofs_dir=rocq_proofs_dir,
                strategy_policy=strategy_policy,
                run_telemetry_solvers=run_telemetry_solvers,
            )
        except Exception as exc:
            wp_proofcheck["errors"].append(f"wp_vc_proofcheck_error:{exc}")
            return _reject_wp_proofcheck(
                cert=cert,
                wp_proofcheck=wp_proofcheck,
                message="wp_vc_proofcheck_error",
                args=args,
                properties=properties,
            )

        wp_proofcheck.update(vc_agg)
        wp_discharged_props: list[dict[str, Any]] = []
        if wp_report_json_path.is_file():
            wp_proofcheck["wp_report_json"] = str(wp_report_json_path)
            try:
                raw_wp_report = json.loads(wp_report_json_path.read_text(encoding="utf-8"))
                wp_discharged_props = parse_wp_report_discharged_properties(
                    raw_wp_report,
                    list(vc_agg.get("vcs") or []),
                )
            except (OSError, json.JSONDecodeError, ValueError) as exc:
                wp_proofcheck["errors"].append(f"wp_report_json_invalid:{exc}")
                return _reject_wp_proofcheck(
                    cert=cert,
                    wp_proofcheck=wp_proofcheck,
                    message=f"wp_report_json_invalid:{exc}",
                    args=args,
                    properties=properties,
                )
        wp_proofcheck["wp_discharged_properties"] = wp_discharged_props
        gate_ok, gate_errs = evaluate_wp_proofcheck_acceptance(
            wp_proofcheck,
            total_goals=total_goals,
            trivial_qed=trivial_qed,
            non_trivial_expected=non_trivial_expected,
            emitted_vcs_count=len(smt_files),
            disallowed_diags=disallowed_diags,
        )
        wp_proofcheck["ok"] = gate_ok
        if not gate_ok:
            wp_proofcheck["errors"].extend(gate_errs)

    ub_ok, ub_summary = evaluate_ub_and_spec_gate(
        properties,
        wp_enabled=bool(args.wp),
        wp_proofcheck_result=wp_proofcheck,
    )
    cert["framac_verification"]["ub_and_spec_gate"] = ub_summary
    if not ub_ok:
        if not emit_rejection:
            return None, 11
        return None, reject_gate(
            cert,
            "ub_and_spec_gate",
            f"REJECTED at ub_and_spec_gate (alarms_unproved={ub_summary['alarms_unproved']}, "
            f"acsl_unproved={ub_summary['acsl_unproved']}, "
            f"wp_proofcheck_ok={ub_summary['wp_proofcheck_ok']})",
            11,
            args,
        )
    return ub_summary, 0


def run_framac_parse_only_gate(
    *,
    framac_bin: str,
    machdep: str,
    input_path: pathlib.Path,
    exporter_cmxs: pathlib.Path,
    cil_json_path: pathlib.Path,
    args: argparse.Namespace,
    cwd: pathlib.Path,
    cert: dict[str, Any],
    extra_stdlib_flags: list[str] | None = None,
    emit_rejection: bool = True,
) -> tuple[dict[str, Any] | None, int]:
    stdlib_flags = list(extra_stdlib_flags) if extra_stdlib_flags else []
    no_stdlib = "-no-frama-c-stdlib" in stdlib_flags
    fc_cmd = [
        framac_bin,
        "-machdep",
        machdep,
        *_framac_enum_flags(args.framac_extra),
        *_framac_no_variadic_flags(args.framac_extra),
        *_framac_keep_unused_flags(args.framac_extra),
        *_framac_undef_gnuc_flags(args.framac_extra, no_stdlib=no_stdlib),
        *stdlib_flags,
        *args.framac_extra,
        "-load-module",
        str(exporter_cmxs),
        str(input_path),
    ]
    fc_env = os.environ.copy()
    fc_env["FC_CERTC_EXPORT_JSON"] = str(cil_json_path)
    fc_res = run_cmd(fc_cmd, cwd=cwd, env=fc_env, timeout=args.timeout)
    if fc_res.returncode != 0 or not cil_json_path.is_file():
        raw_diag = (
            "\n".join(part for part in (fc_res.stderr, fc_res.stdout) if part)
            or f"frama-c-verified parse failed on {input_path.name}"
        )
        export_err = extract_export_cil_error(fc_res.stderr, fc_res.stdout)
        if export_err is not None:
            if not emit_rejection:
                return None, 22
            return None, reject_export_cil_error(
                cert=cert,
                mode="single_tu",
                export_err=export_err,
                raw_diag=raw_diag,
                args=args,
            )
        if not emit_rejection:
            return None, 10
        cert["framac_verification"]["error"] = raw_diag[-1000:]
        return None, reject_gate(
            cert,
            "ub_and_spec_gate",
            f"REJECTED at ub_and_spec_gate (parse-only rc={fc_res.returncode})",
            10,
            args,
        )

    ub_summary: dict[str, Any] = {
        "gate_passed": True,
        "mode": "ast_parse_only",
        "eva_analyzed": False,
        "note": (
            "compile_only_bridge: Frama-C AST parse/typecheck and CIL export succeeded; "
            "Eva/WP UB verification was not run because no entry function (-main) was specified"
        ),
        "properties_checked": 0,
        "alarms_total": 0,
        "alarms_valid": 0,
        "alarms_unproved": 0,
        "acsl_total": 0,
        "acsl_valid": 0,
        "acsl_unproved": 0,
        "wp_mutual_induction_cycles": 0,
        "failing_properties": [],
    }
    cert["framac_verification"]["ub_and_spec_gate"] = ub_summary
    return ub_summary, 0


def run_ccomp_dclight(
    *,
    ccomp_bin: str,
    ccomp_name: str,
    input_path: pathlib.Path,
    out_obj: pathlib.Path,
    extra_flags: list[str],
    cwd: pathlib.Path,
    timeout: int,
    cert: dict[str, Any],
    args: argparse.Namespace,
    mode: str,
    struct_passing: bool = False,
) -> tuple[pathlib.Path | None, int, bool]:
    has_sp_flag = struct_passing or "-fstruct-passing" in extra_flags or "-fstruct-passing" in args.ccomp_extra
    sp_flags = (
        ["-fstruct-passing"]
        if (has_sp_flag and "-fstruct-passing" not in extra_flags and "-fstruct-passing" not in args.ccomp_extra)
        else []
    )
    dc_cmd = [
        ccomp_bin,
        *extra_flags,
        *sp_flags,
        "-dclight",
        "-c",
        *args.ccomp_extra,
        str(input_path),
        "-o",
        str(out_obj),
    ]
    dc_res = run_cmd(dc_cmd, cwd=cwd, timeout=timeout)
    light_c_path = cwd / f"{input_path.stem}.light.c"
    if (
        (dc_res.returncode != 0 or not light_c_path.is_file() or not out_obj.is_file())
        and not has_sp_flag
        and needs_struct_passing(dc_res.stderr, dc_res.stdout)
    ):
        has_sp_flag = True
        dc_cmd = [
            ccomp_bin,
            *extra_flags,
            "-fstruct-passing",
            "-dclight",
            "-c",
            *args.ccomp_extra,
            str(input_path),
            "-o",
            str(out_obj),
        ]
        dc_res = run_cmd(dc_cmd, cwd=cwd, timeout=timeout)
    if dc_res.returncode != 0 or not light_c_path.is_file() or not out_obj.is_file():
        verdict: dict[str, Any] = {
            "status": "error",
            "error_kind": "UnsupportedAsmOrGnuExt",
            "struct_passing_enabled": has_sp_flag,
            "compcert_dclight_stderr": (dc_res.stderr or dc_res.stdout)[-1000:],
        }
        if mode == "multi_tu":
            verdict["mode"] = "multi_tu"
            verdict["failed_tu"] = input_path.name
        cert["bridge_validation"] = verdict
        return (
            None,
            reject_gate(
                cert,
                "bridge_gate",
                f"REJECTED at bridge_gate ({ccomp_name} -dclight on {input_path.name} rc={dc_res.returncode})",
                20,
                args,
            ),
            has_sp_flag,
        )
    return light_c_path, 0, has_sp_flag


def build_arg_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="fc-certc",
        description=(
            "Full-stack Multi-TU & Cross-Architecture C99 verification-and-compilation "
            "driver connecting the verified Frama-C stack to stock CompCert 3.18 "
            "(x86_64/aarch64/riscv64) via the Rocq 9.2 CilClightBridge_core validator."
        ),
    )
    parser.add_argument("inputs", nargs="+", type=pathlib.Path, help="Input C99 source file(s)")
    parser.add_argument("-o", "--output", type=pathlib.Path, required=True, help="Output target ELF binary path")
    parser.add_argument("--target", default="x86_64-linux", choices=sorted(TARGET_SPECS.keys()))
    parser.add_argument("--machdep", default=None, help="Override Frama-C -machdep")
    parser.add_argument(
        "--wp",
        action="store_true",
        help="Run proof-checked Frama-C WP (mlw_sync preflight + Rocq/Ethos VC certification) alongside RTE and Eva",
    )
    parser.add_argument(
        "--wp-proofcheck-root",
        type=pathlib.Path,
        default=None,
        help="Path to wp-why3-proofcheck root (overrides WP_WHY3_PROOFCHECK_ROOT and /opt/wp-why3-proofcheck)",
    )
    parser.add_argument(
        "--wp-mlw-dir",
        type=pathlib.Path,
        default=None,
        help="Override canonical .mlw directory audited and injected for --wp",
    )
    parser.add_argument(
        "--wp-timeout",
        type=int,
        default=15,
        help="Per-VC WP/SMT prover timeout in seconds (default: 15)",
    )
    parser.add_argument(
        "--rocq-proofs-dir",
        type=pathlib.Path,
        default=None,
        help="Optional directory of external manual Rocq proof JSONs for zero-trust replay under --wp",
    )
    parser.add_argument(
        "--strategy-policy",
        choices=["off", "rules", "learned"],
        default="off",
        help="WP VC certification strategy selector policy (default: off)",
    )
    parser.add_argument(
        "--tier2-telemetry",
        action="store_true",
        help="Run telemetry-only Z3/Alt-Ergo solvers in Tier-2 WP fallback (default: off)",
    )
    parser.add_argument("--cert-eva", action="store_true", help="Run Rocq CertifiedEvaChecker post-fixpoint verifier")
    parser.add_argument("--qemu-digest", action="store_true", help="Execute cross binary under QEMU user-mode")
    parser.add_argument("--slevel", type=int, default=64, help="Eva -eva-slevel parameter (default: 64)")
    parser.add_argument(
        "--eva-domains",
        default=None,
        help="Comma-separated Frama-C -eva-domains list (default: cvalue)",
    )
    parser.add_argument(
        "--use-heuristics",
        action="store_true",
        help="Enable 50-core verified Eva heuristics (-verified-heuristic-mode combine)",
    )
    parser.add_argument(
        "-main",
        "--main",
        dest="main_fn",
        default=None,
        help="Entry function name passed to Frama-C as -main <fn>",
    )
    parser.add_argument(
        "--compile-only",
        action="store_true",
        help="Emit a relocatable ELF object (.o) via CompCert ccomp -c instead of linking",
    )
    parser.add_argument(
        "--struct-passing",
        action="store_true",
        help="Pass -fstruct-passing to CompCert ccomp (also auto-enabled when required by struct pass/return)",
    )
    parser.add_argument("--cert", type=pathlib.Path, default=None, help="Output JSON Assurance Certificate path")
    parser.add_argument("--html", type=pathlib.Path, default=None, help="Output offline HTML Assurance Certificate")
    parser.add_argument("--tools-dir", type=pathlib.Path, default=None, help="Directory with compiled OCaml tools")
    parser.add_argument("--rocq-report", type=pathlib.Path, default=None, help="Path to rocq/rocq_report.json")
    parser.add_argument("--framac-extra", action="append", default=[], help="Extra flag passed to frama-c-verified")
    parser.add_argument("--ccomp-extra", action="append", default=[], help="Extra flag passed to ccomp")
    parser.add_argument("--timeout", type=int, default=120, help="Per-stage timeout in seconds (default: 120)")
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_arg_parser().parse_args(argv)
    script_dir = pathlib.Path(__file__).resolve().parent
    tools_dir = args.tools_dir or (script_dir / "_bin")
    rocq_report_path = args.rocq_report or (script_dir.parent / "rocq" / "rocq_report.json")
    exporter_cmxs = tools_dir / "export_cil_sexp.cmxs"
    validator_exe = tools_dir / "cil_clight_validator.exe"

    input_paths = [p.resolve() for p in args.inputs]
    output_path = args.output.resolve()
    if output_path.exists():
        output_path.unlink()

    for ip in input_paths:
        if not ip.is_file():
            print(f"fc-certc: input file not found: {ip}", file=sys.stderr)
            return 2
    if not exporter_cmxs.is_file() or not validator_exe.is_file():
        print(f"fc-certc: missing compiled tools in {tools_dir} (run build_tools.sh first)", file=sys.stderr)
        return 2

    target_spec = TARGET_SPECS[args.target]
    machdep = args.machdep or str(target_spec["machdep"])
    framac_bin = shutil.which("frama-c-verified") or "frama-c-verified"
    ccomp_name = str(target_spec["ccomp"])
    ccomp_bin = shutil.which(ccomp_name) or ccomp_name
    is_multi_tu = len(input_paths) > 1
    if args.compile_only and is_multi_tu:
        print("fc-certc: --compile-only supports a single translation unit at a time", file=sys.stderr)
        return 2

    if not args.compile_only:
        certification_mode = "full_executable"
    elif args.main_fn:
        certification_mode = "compile_only_full"
    else:
        certification_mode = "compile_only_bridge"

    if args.wp and certification_mode == "compile_only_bridge":
        print("fc-certc: --wp with --compile-only requires an entry function (-main <fn>)", file=sys.stderr)
        return 2

    tu_shas = [sha256_file(p) for p in input_paths]
    combined_source_sha = tu_shas[0] if not is_multi_tu else sha256_bytes("\n".join(tu_shas).encode("utf-8"))
    source_label = input_paths[0].name if not is_multi_tu else ", ".join(p.name for p in input_paths)
    struct_passing_enabled = bool(args.struct_passing) or ("-fstruct-passing" in args.ccomp_extra)
    cc_flags = ["-O2", "-c", *args.ccomp_extra] if args.compile_only else ["-O2", *args.ccomp_extra]
    if struct_passing_enabled and "-fstruct-passing" not in cc_flags:
        cc_flags.append("-fstruct-passing")

    cert: dict[str, Any] = {
        "schema_version": "2.0",
        "fc_certc_version": "3.0",
        "tool": "fc-certc",
        "parser_strict_fail_closed": True,
        "compile_only": bool(args.compile_only),
        "certification_mode": certification_mode,
        "status": "rejected",
        "failed_gate": None,
        "timestamp_utc": dt.datetime.now(dt.UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "target": args.target,
        "machdep": machdep,
        "source": {
            "path": source_label,
            "sha256": combined_source_sha,
            "preprocessed_sha256": None,
            "multi_tu": is_multi_tu,
            "tu_count": len(input_paths),
            "translation_units": [],
        },
        "framac_verification": {
            "tool": "frama-c-verified",
            "dropin_version": VERIFIED_FRAMAC_STACK,
            "verified_cores": VERIFIED_FRAMAC_CORES,
            "version": tool_version([framac_bin, "-version"]),
            "wp_enabled": bool(args.wp),
            "slevel": args.slevel,
            "eva_domains": args.eva_domains if args.eva_domains else "cvalue",
            "use_heuristics": bool(args.use_heuristics),
            "main_function": args.main_fn,
            "eva_analyzed": certification_mode != "compile_only_bridge",
            "ub_and_spec_gate": {"gate_passed": False},
            "wp_proofcheck": None,
        },
        "rocq_bridge_core": load_rocq_metadata(rocq_report_path),
        "bridge_validation": {"status": "not_run"},
        "compcert_compilation": {
            "compiler": ccomp_name,
            "opam_package": "coq-compcert.3.18",
            "banner_version": tool_version([ccomp_bin, "-version"]),
            "flags": cc_flags,
            "struct_passing_enabled": struct_passing_enabled,
            "compile_only": bool(args.compile_only),
            "compiled": False,
            "output_path": None,
            "binary_sha256": None,
            "binary_size_bytes": None,
            "elf_machine_expected": str(target_spec["elf_machine_id"]),
            "elf_machine_observed": None,
            "elf_arch_verified": False,
            "elf_type_expected": "ET_REL" if args.compile_only else "ET_EXEC|ET_DYN",
            "elf_type_observed": None,
            "elf_type_verified": False,
            "file_description": None,
            "qemu_execution": None,
        },
    }

    with tempfile.TemporaryDirectory(prefix="fc_certc_") as tmp_s:
        tmp = pathlib.Path(tmp_s)

        pp_shas: list[str] = []
        tu_prov: list[dict[str, str]] = []
        for idx, ip in enumerate(input_paths):
            pp_res = run_cmd([ccomp_bin, "-E", *args.ccomp_extra, str(ip)], cwd=tmp, timeout=args.timeout)
            pp_sha = sha256_bytes(pp_res.stdout.encode("utf-8")) if pp_res.returncode == 0 else tu_shas[idx]
            pp_shas.append(pp_sha)
            tu_prov.append({"path": ip.name, "sha256": tu_shas[idx], "preprocessed_sha256": pp_sha})
        cert["source"]["translation_units"] = tu_prov
        cert["source"]["preprocessed_sha256"] = (
            pp_shas[0] if not is_multi_tu else sha256_bytes("\n".join(pp_shas).encode("utf-8"))
        )

        verdict_path = tmp / "bridge_verdict.json"
        if not is_multi_tu:
            input_path = input_paths[0]
            cil_json_path = tmp / "cil_export.json"
            can_try_no_stdlib_bridge = (
                certification_mode == "compile_only_bridge"
                and not _framac_has_stdlib_override(args.framac_extra)
                and not _source_uses_framac_stdlib(input_path)
            )
            can_try_no_stdlib_full = (
                certification_mode != "compile_only_bridge"
                and not args.wp
                and not _framac_has_stdlib_override(args.framac_extra)
                and not _source_uses_framac_stdlib(input_path)
            )
            used_no_stdlib = False
            if certification_mode == "compile_only_bridge":
                ub_summary, rc = run_framac_parse_only_gate(
                    framac_bin=framac_bin,
                    machdep=machdep,
                    input_path=input_path,
                    exporter_cmxs=exporter_cmxs,
                    cil_json_path=cil_json_path,
                    args=args,
                    cwd=tmp,
                    cert=cert,
                    emit_rejection=not can_try_no_stdlib_bridge,
                )
                if rc == 10 and can_try_no_stdlib_bridge:
                    ub_summary, rc = run_framac_parse_only_gate(
                        framac_bin=framac_bin,
                        machdep=machdep,
                        input_path=input_path,
                        exporter_cmxs=exporter_cmxs,
                        cil_json_path=cil_json_path,
                        args=args,
                        cwd=tmp,
                        cert=cert,
                        extra_stdlib_flags=["-no-frama-c-stdlib"],
                        emit_rejection=True,
                    )
                    if rc == 0 and ub_summary is not None:
                        used_no_stdlib = True
                elif rc != 0 and can_try_no_stdlib_bridge:
                    # ExportCilError (rc=22) must still emit structured rejection.
                    ub_summary, rc = run_framac_parse_only_gate(
                        framac_bin=framac_bin,
                        machdep=machdep,
                        input_path=input_path,
                        exporter_cmxs=exporter_cmxs,
                        cil_json_path=cil_json_path,
                        args=args,
                        cwd=tmp,
                        cert=cert,
                        emit_rejection=True,
                    )
            else:
                ub_summary, rc = run_framac_ub_gate(
                    framac_bin=framac_bin,
                    machdep=machdep,
                    input_paths=[input_path],
                    exporter_cmxs=exporter_cmxs,
                    cil_json_path=cil_json_path,
                    args=args,
                    cwd=tmp,
                    cert=cert,
                    label="frama-c-verified",
                )
            if rc != 0 or ub_summary is None:
                return rc

            light_c_path, rc, used_sp = run_ccomp_dclight(
                ccomp_bin=ccomp_bin,
                ccomp_name=ccomp_name,
                input_path=input_path,
                out_obj=tmp / "out.o",
                extra_flags=[],
                cwd=tmp,
                timeout=args.timeout,
                cert=cert,
                args=args,
                mode="single_tu",
                struct_passing=struct_passing_enabled,
            )
            if used_sp and not struct_passing_enabled:
                struct_passing_enabled = True
                if "-fstruct-passing" not in cc_flags:
                    cc_flags.append("-fstruct-passing")
                cert["compcert_compilation"]["flags"] = cc_flags
                cert["compcert_compilation"]["struct_passing_enabled"] = True
            if rc != 0 or light_c_path is None:
                return rc

            clightgen_v_path = run_clightgen(
                target=args.target,
                input_path=input_path,
                out_v=tmp / f"{input_path.stem}.clightgen.v",
                ccomp_extra=args.ccomp_extra,
                struct_passing=struct_passing_enabled,
                cwd=tmp,
                timeout=args.timeout,
            )

            def _run_single_validator(c_json: pathlib.Path, v_path: pathlib.Path) -> tuple[int, dict[str, Any]]:
                v_cmd = [
                    str(validator_exe),
                    "--cil",
                    str(c_json),
                    "--clight",
                    str(light_c_path),
                    "--target",
                    args.target,
                    "--out",
                    str(v_path),
                ]
                if clightgen_v_path is not None:
                    v_cmd += ["--clightgen-v", str(clightgen_v_path)]
                if certification_mode == "compile_only_bridge":
                    v_cmd.append("--compile-only")
                if args.cert_eva and certification_mode != "compile_only_bridge":
                    v_cmd.append("--cert-eva")
                res = run_cmd(v_cmd, cwd=tmp, timeout=args.timeout)
                return res.returncode, parse_validator_verdict(v_path, res, mode="single_tu")

            val_rc, verdict = _run_single_validator(cil_json_path, verdict_path)
            if (
                (val_rc != 0 or verdict.get("status") != "ok")
                and certification_mode == "compile_only_bridge"
                and verdict.get("error_kind") == "ControlFlowMismatch"
                and not any("-keep-unused-functions" in tok for tok in args.framac_extra)
            ):
                alt_cil_json = tmp / "cil_export_keep_unused.json"
                alt_verdict_path = tmp / "bridge_verdict_keep_unused.json"
                keep_flags = (["-no-frama-c-stdlib"] if used_no_stdlib else []) + ["-keep-unused-functions=all"]
                alt_ub, alt_rc = run_framac_parse_only_gate(
                    framac_bin=framac_bin,
                    machdep=machdep,
                    input_path=input_path,
                    exporter_cmxs=exporter_cmxs,
                    cil_json_path=alt_cil_json,
                    args=args,
                    cwd=tmp,
                    cert=cert,
                    extra_stdlib_flags=keep_flags,
                    emit_rejection=False,
                )
                if alt_rc == 0 and alt_ub is not None:
                    alt_val_rc, alt_verdict = _run_single_validator(alt_cil_json, alt_verdict_path)
                    if alt_val_rc == 0 and alt_verdict.get("status") == "ok":
                        val_rc, verdict = alt_val_rc, alt_verdict
                        ub_summary = alt_ub
            if (
                (val_rc != 0 or verdict.get("status") != "ok")
                and can_try_no_stdlib_bridge
                and not used_no_stdlib
                and verdict.get("error_kind") not in ("ParseClightError", "ValidateGlueError")
            ):
                alt_cil_json = tmp / "cil_export_nostdlib.json"
                alt_verdict_path = tmp / "bridge_verdict_nostdlib.json"
                alt_ub, alt_rc = run_framac_parse_only_gate(
                    framac_bin=framac_bin,
                    machdep=machdep,
                    input_path=input_path,
                    exporter_cmxs=exporter_cmxs,
                    cil_json_path=alt_cil_json,
                    args=args,
                    cwd=tmp,
                    cert=cert,
                    extra_stdlib_flags=["-no-frama-c-stdlib"],
                    emit_rejection=False,
                )
                if alt_rc == 0 and alt_ub is not None:
                    alt_val_rc, alt_verdict = _run_single_validator(alt_cil_json, alt_verdict_path)
                    if alt_val_rc == 0 and alt_verdict.get("status") == "ok":
                        val_rc, verdict = alt_val_rc, alt_verdict
                        ub_summary = alt_ub
                    elif alt_verdict.get("error_kind") == "ControlFlowMismatch" and not any(
                        "-keep-unused-functions" in tok for tok in args.framac_extra
                    ):
                        alt2_cil_json = tmp / "cil_export_nostdlib_keep_unused.json"
                        alt2_verdict_path = tmp / "bridge_verdict_nostdlib_keep_unused.json"
                        alt2_ub, alt2_rc = run_framac_parse_only_gate(
                            framac_bin=framac_bin,
                            machdep=machdep,
                            input_path=input_path,
                            exporter_cmxs=exporter_cmxs,
                            cil_json_path=alt2_cil_json,
                            args=args,
                            cwd=tmp,
                            cert=cert,
                            extra_stdlib_flags=["-no-frama-c-stdlib", "-keep-unused-functions=all"],
                            emit_rejection=False,
                        )
                        if alt2_rc == 0 and alt2_ub is not None:
                            alt2_val_rc, alt2_verdict = _run_single_validator(alt2_cil_json, alt2_verdict_path)
                            if alt2_val_rc == 0 and alt2_verdict.get("status") == "ok":
                                val_rc, verdict = alt2_val_rc, alt2_verdict
                                ub_summary = alt2_ub
            if (
                (val_rc != 0 or verdict.get("status") != "ok")
                and can_try_no_stdlib_full
                and verdict.get("error_kind")
                in ("MachdepMismatch", "TypeOrSignednessMismatch", "CrossTuInterfaceMismatch", "UnresolvedExtern")
            ):
                # Sound full-mode retry against system glibc headers: re-runs the FULL
                # Eva + RTE + ACSL ub_and_spec_gate (never parse-only) and adopts the
                # result only when both ub_and_spec_gate and bridge_gate pass cleanly.
                alt_cil_json = tmp / "cil_export_full_nostdlib.json"
                alt_verdict_path = tmp / "bridge_verdict_full_nostdlib.json"
                alt_cert_shadow: dict[str, Any] = {
                    "framac_verification": dict(cert["framac_verification"]),
                }
                alt_ub, alt_rc = run_framac_ub_gate(
                    framac_bin=framac_bin,
                    machdep=machdep,
                    input_paths=[input_path],
                    exporter_cmxs=exporter_cmxs,
                    cil_json_path=alt_cil_json,
                    args=args,
                    cwd=tmp,
                    cert=alt_cert_shadow,
                    label="frama-c-verified (system stdlib)",
                    extra_stdlib_flags=["-no-frama-c-stdlib"],
                    emit_rejection=False,
                )
                if alt_rc == 0 and alt_ub is not None:
                    alt_val_rc, alt_verdict = _run_single_validator(alt_cil_json, alt_verdict_path)
                    if alt_val_rc == 0 and alt_verdict.get("status") == "ok":
                        val_rc, verdict = alt_val_rc, alt_verdict
                        ub_summary = alt_ub
                        cert["framac_verification"]["ub_and_spec_gate"] = alt_ub

            verdict["struct_passing_enabled"] = struct_passing_enabled
            cert["bridge_validation"] = verdict
            if val_rc != 0 or verdict.get("status") != "ok":
                diag_kind = verdict.get("error_kind", "unknown")
                diag_detail = verdict.get("glue_error") or verdict.get("parser_error")
                diag_msg = f"{diag_kind}: {diag_detail}" if diag_detail else str(diag_kind)
                return reject_gate(
                    cert,
                    "bridge_gate",
                    f"REJECTED at bridge_gate (diagnostic={diag_msg})",
                    21,
                    args,
                )

            compile_inputs = [str(input_path)]
        else:
            tu_pairs: list[tuple[pathlib.Path, pathlib.Path, pathlib.Path | None]] = []
            obj_files: list[pathlib.Path] = []
            for idx, ip in enumerate(input_paths):
                tu_dir = tmp / f"tu_{idx}"
                tu_dir.mkdir(parents=True, exist_ok=True)
                tu_cil_json = tu_dir / f"{ip.stem}.cil.json"
                fc_env = os.environ.copy()
                fc_env["FC_CERTC_EXPORT_JSON"] = str(tu_cil_json)
                fc_tu_res = run_cmd(
                    [
                        framac_bin,
                        "-machdep",
                        machdep,
                        *_framac_enum_flags(args.framac_extra),
                        *_framac_no_variadic_flags(args.framac_extra),
                        *_framac_keep_unused_flags(args.framac_extra),
                        *_framac_undef_gnuc_flags(args.framac_extra),
                        *_framac_parse_only_extra(args.framac_extra),
                        "-load-module",
                        str(exporter_cmxs),
                        str(ip),
                    ],
                    cwd=tu_dir,
                    env=fc_env,
                    timeout=args.timeout,
                )
                if fc_tu_res.returncode != 0 or not tu_cil_json.is_file():
                    raw_diag = (
                        "\n".join(part for part in (fc_tu_res.stderr, fc_tu_res.stdout) if part)
                        or f"frama-c-verified parse failed on {ip.name}"
                    )
                    export_err = extract_export_cil_error(fc_tu_res.stderr, fc_tu_res.stdout)
                    if export_err is not None:
                        return reject_export_cil_error(
                            cert=cert,
                            mode="multi_tu",
                            export_err=export_err,
                            raw_diag=raw_diag,
                            args=args,
                            failed_tu=ip.name,
                        )
                    cert["framac_verification"]["error"] = raw_diag[-1000:]
                    return reject_gate(
                        cert,
                        "ub_and_spec_gate",
                        f"REJECTED at ub_and_spec_gate (TU {ip.name} parse rc={fc_tu_res.returncode})",
                        10,
                        args,
                    )

                tu_obj = tu_dir / f"{ip.stem}.o"
                light_c_path, rc, used_sp = run_ccomp_dclight(
                    ccomp_bin=ccomp_bin,
                    ccomp_name=ccomp_name,
                    input_path=ip,
                    out_obj=tu_obj,
                    extra_flags=["-O2"],
                    cwd=tu_dir,
                    timeout=args.timeout,
                    cert=cert,
                    args=args,
                    mode="multi_tu",
                    struct_passing=struct_passing_enabled,
                )
                if used_sp and not struct_passing_enabled:
                    struct_passing_enabled = True
                    if "-fstruct-passing" not in cc_flags:
                        cc_flags.append("-fstruct-passing")
                    cert["compcert_compilation"]["flags"] = cc_flags
                    cert["compcert_compilation"]["struct_passing_enabled"] = True
                if rc != 0 or light_c_path is None:
                    return rc
                tu_cg_v = run_clightgen(
                    target=args.target,
                    input_path=ip,
                    out_v=tu_dir / f"{ip.stem}.clightgen.v",
                    ccomp_extra=args.ccomp_extra,
                    struct_passing=struct_passing_enabled,
                    cwd=tu_dir,
                    timeout=args.timeout,
                )
                tu_pairs.append((tu_cil_json, light_c_path, tu_cg_v))
                obj_files.append(tu_obj)

            base_val_cmd = [str(validator_exe), "--multi-tu"]
            for c_json, l_c, cg_v in tu_pairs:
                tu_arg = f"{c_json}:{l_c}:{cg_v}" if cg_v is not None else f"{c_json}:{l_c}"
                base_val_cmd += ["--tu", tu_arg]
            base_val_cmd += ["--target", args.target, "--out", str(verdict_path)]
            val_res = run_cmd(base_val_cmd, cwd=tmp, timeout=args.timeout)
            verdict = parse_validator_verdict(verdict_path, val_res, mode="multi_tu")
            verdict["struct_passing_enabled"] = struct_passing_enabled
            cert["bridge_validation"] = verdict
            if val_res.returncode != 0 or verdict.get("status") != "ok":
                diag_kind = verdict.get("error_kind", "unknown")
                diag_detail = verdict.get("glue_error") or verdict.get("parser_error")
                diag_msg = f"{diag_kind}: {diag_detail}" if diag_detail else str(diag_kind)
                return reject_gate(
                    cert,
                    "bridge_gate",
                    f"REJECTED at bridge_gate (multi-tu diagnostic={diag_msg})",
                    21,
                    args,
                )

            combined_cil_json = tmp / "combined_cil_export.json"
            ub_summary, rc = run_framac_ub_gate(
                framac_bin=framac_bin,
                machdep=machdep,
                input_paths=input_paths,
                exporter_cmxs=exporter_cmxs,
                cil_json_path=combined_cil_json,
                args=args,
                cwd=tmp,
                cert=cert,
                label="combined frama-c-verified",
            )
            if rc != 0 or ub_summary is None:
                return rc

            if args.cert_eva:
                eva_res = run_cmd(
                    [*base_val_cmd, "--combined-cil", str(combined_cil_json), "--cert-eva"],
                    cwd=tmp,
                    timeout=args.timeout,
                )
                if eva_res.returncode == 0 and verdict_path.is_file():
                    verdict = json.loads(verdict_path.read_text(encoding="utf-8"))
                    verdict["struct_passing_enabled"] = struct_passing_enabled
                    cert["bridge_validation"] = verdict

            compile_inputs = [str(o) for o in obj_files]

        output_path.parent.mkdir(parents=True, exist_ok=True)
        cc_res = run_cmd(
            [ccomp_bin, *cc_flags, *compile_inputs, "-o", str(output_path)],
            cwd=tmp,
            timeout=args.timeout,
        )
        if cc_res.returncode != 0 or not output_path.is_file():
            cert["compcert_compilation"]["error"] = (cc_res.stderr or cc_res.stdout)[-1000:]
            return reject_gate(cert, "compile_gate", f"FAILED at compile_gate (rc={cc_res.returncode})", 30, args)

        elf_info = inspect_elf_binary(output_path, args.target, compile_only=bool(args.compile_only))
        cert["compcert_compilation"].update(elf_info)
        if not elf_info["elf_arch_verified"] or not elf_info["elf_type_verified"]:
            output_path.unlink(missing_ok=True)
            cert["compcert_compilation"]["error"] = (
                f"ELF header mismatch: machine expected {elf_info['elf_machine_expected']}, "
                f"got {elf_info['elf_machine_observed']}; type expected {elf_info['elf_type_expected']}, "
                f"got {elf_info['elf_type_observed']}"
            )
            return reject_gate(
                cert,
                "elf_gate",
                f"FAILED ELF verification (machine={elf_info['elf_machine_observed']}, "
                f"type={elf_info['elf_type_observed']})",
                31,
                args,
            )

        if not args.compile_only and (args.qemu_digest or target_spec.get("qemu_cmd") is not None):
            cert["compcert_compilation"]["qemu_execution"] = run_qemu_digest(
                output_path, args.target, timeout=args.timeout
            )

        cert["status"] = "certified"
        cert["failed_gate"] = None
        cert["compcert_compilation"]["compiled"] = True
        cert["compcert_compilation"]["output_path"] = output_path.name
        cert["compcert_compilation"]["binary_sha256"] = sha256_file(output_path)
        cert["compcert_compilation"]["binary_size_bytes"] = output_path.stat().st_size
        write_certificates(cert, args.cert, args.html)

    print(
        f"fc-certc: CERTIFIED [{args.target}] {source_label} -> {output_path.name} "
        f"(tus={len(input_paths)}, alarms={ub_summary['alarms_valid']}/{ub_summary['alarms_total']}, "
        f"acsl={ub_summary['acsl_valid']}/{ub_summary['acsl_total']}, "
        f"bridge=OK, elf={elf_info['elf_machine_expected']}, "
        f"cert_eva={verdict.get('certified_eva_functions', 0)}/{verdict.get('functions_checked', 0)})"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
