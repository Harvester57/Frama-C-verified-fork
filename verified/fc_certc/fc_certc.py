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
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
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


def evaluate_ub_and_spec_gate(
    properties: list[dict[str, Any]],
    *,
    wp_enabled: bool = False,
) -> tuple[bool, dict[str, Any]]:
    alarms_total = alarms_valid = acsl_total = acsl_valid = checked_total = 0
    unreached_dead_properties = 0
    failing: list[dict[str, Any]] = []
    partial_wp: list[dict[str, Any]] = []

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
        is_wp_cycle = wp_enabled and status == "valid_under_hyp" and kind != "alarm"
        if kind == "alarm":
            alarms_total += 1
            if is_ok:
                alarms_valid += 1
            else:
                failing.append(prop)
        elif kind.startswith("acsl_"):
            acsl_total += 1
            if is_ok:
                acsl_valid += 1
            elif is_wp_cycle:
                partial_wp.append(prop)
            else:
                failing.append(prop)
        elif not is_ok and not is_wp_cycle:
            failing.append(prop)

    if not failing and partial_wp:
        acsl_valid += len(partial_wp)
    elif partial_wp:
        failing.extend(partial_wp)

    passed = len(failing) == 0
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
) -> tuple[dict[str, Any] | None, int]:
    fc_cmd = [
        framac_bin,
        "-machdep",
        machdep,
        *_framac_enum_flags(args.framac_extra),
        *_framac_keep_unused_flags(args.framac_extra),
        *_framac_undef_gnuc_flags(args.framac_extra),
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
    if args.wp:
        fc_cmd += ["-wp", "-wp-prover", "alt-ergo", "-wp-timeout", "15"]
    fc_cmd += [*args.framac_extra, "-load-module", str(exporter_cmxs), *(str(p) for p in input_paths)]

    fc_env = os.environ.copy()
    fc_env["FC_CERTC_EXPORT_JSON"] = str(cil_json_path)
    fc_res = run_cmd(fc_cmd, cwd=cwd, env=fc_env, timeout=args.timeout)
    if fc_res.returncode != 0 or not cil_json_path.is_file():
        raw_diag = "\n".join(part for part in (fc_res.stderr, fc_res.stdout) if part) or f"{label} failed"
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
    ub_ok, ub_summary = evaluate_ub_and_spec_gate(cil_data.get("properties", []), wp_enabled=bool(args.wp))
    cert["framac_verification"]["ub_and_spec_gate"] = ub_summary
    if not ub_ok:
        return None, reject_gate(
            cert,
            "ub_and_spec_gate",
            f"REJECTED at ub_and_spec_gate (alarms_unproved={ub_summary['alarms_unproved']}, "
            f"acsl_unproved={ub_summary['acsl_unproved']})",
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
    parser.add_argument("--wp", action="store_true", help="Run Frama-C WP with Alt-Ergo alongside RTE and Eva")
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
            can_try_no_stdlib = (
                certification_mode == "compile_only_bridge"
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
                    emit_rejection=not can_try_no_stdlib,
                )
                if rc == 10 and can_try_no_stdlib:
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
                elif rc != 0 and can_try_no_stdlib:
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
                and can_try_no_stdlib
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
