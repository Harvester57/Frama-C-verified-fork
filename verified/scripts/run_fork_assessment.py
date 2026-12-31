#!/usr/bin/env python3
"""Self-contained assessment suite for Frama-C-verified-fork.

Validates the compiled and installed verified Frama-C binary standalone
(no external Frama-C-Verification checkout required):
  1. Manifest & extraction hygiene audit (via audit_manifest.py).
  2. Built-in verified Eva domain registration check (no -load-module).
  3. Kernel operation probes (23/23) + Track 2 Eva reproducers (#4, #106).
  4. All 88 Track 1 verified Eva domain reproducers & controls (built-in).
  5. All 16 Engine taint hook reproducers & controls (native + verified-taint)
     plus the 2 flipped Track 1 taint cases (#34, #48).
  6. Cross-layer simultaneous 8-domain full-stack check (107 cases).
  7. All 36 Non-Eva reproducers & controls (RTE, ACSL, CIL, WP/Qed/Why3).
  8. Optional (--ptests) upstream regression suites of the verified subsystems
     (PTESTS_SUITES); each result that differs from its oracle is attributed,
     known unattributed (reported) or unexpected (a failure), by its entry in
     verified/tests/ptests_classification.json.

Usage:
    python3 verified/scripts/run_fork_assessment.py \
        [--ptests] [--jobs N] [--json-out report.json] [--md-out summary.md] \
        [--reassess-merge-json reassess_merge.json --verification-repo DIR]

The last two options are for the upstream re-assessment workflow only: they
let the manifest audit compare the patched files upstream changed with the
upstream target plus the layer patches (see audit_manifest.py).
"""

from __future__ import annotations

import argparse
import csv
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from typing import Any

FORK_ROOT = Path(__file__).resolve().parents[2]
TESTS_ROOT = FORK_ROOT / "verified" / "tests"

EXPECTED_BUILTIN_DOMAINS = (
    "verified-bitwise",
    "verified-equality",
    "verified-gauges",
    "verified-multidim",
    "verified-octagon",
    "verified-sign",
    "verified-symbolic-locs",
    "verified-taint",
)

FULL_VERIFIED_DOMAINS = (
    "cvalue,verified-sign,verified-equality,verified-symbolic-locs,"
    "verified-taint,verified-octagon,verified-gauges,verified-bitwise,verified-multidim"
)

PTESTS_SUITES = (
    "plugins/eva/tests/value",
    "plugins/eva/tests/float",
    "plugins/eva/tests/builtins",
    "plugins/eva/tests/secure_flow",
    "plugins/eva/tests/numerors",
    "plugins/eva/tests/traces",
    "plugins/eva/tests/mthread",
    "plugins/rte/tests/basic",
    "plugins/rte/tests/manual",
    "plugins/wp/tests/wp_acsl",
    "plugins/wp/tests/wp_bts",
    "plugins/wp/tests/wp_bytes",
    "plugins/wp/tests/wp_eva",
    "plugins/wp/tests/wp_gallery",
    "plugins/wp/tests/wp_hoare",
    # Not plugins/wp/tests/wp_manual: its only test, manual.i, is DONTRUN outside config_qualif,
    # so the default config defines no ptests_config alias there and dune exits 1 when the
    # suite is named, on stock Frama-C as well.
    "plugins/wp/tests/wp_plugin",
    "plugins/wp/tests/wp_region",
    "plugins/wp/tests/wp_store",
    "plugins/wp/tests/wp_tip",
    "plugins/wp/tests/wp_typed",
    "plugins/wp/tests/wp_usage",
    "plugins/region/tests/code",
    "plugins/region/tests/datamodels",
    "plugins/region/tests/guards",
    "plugins/region/tests/region",
    "plugins/alias/tests/basic",
    "plugins/alias/tests/fixed_bugs",
    "plugins/alias/tests/offsets",
    "plugins/alias/tests/real_world",
    "plugins/report/tests/report",
    "plugins/pdg/tests/pdg",
    "plugins/slicing/tests/slicing",
    "plugins/sparecode/tests/sparecode",
    "plugins/impact/tests/impact",
    "plugins/scope/tests/scope",
    "tests/cil",
    "tests/spec",
    "tests/syntax",
    "tests/libc",
    "tests/saveload",
    "tests/misc",
    "tests/pretty_printing",
    "tests/variadic/declared",
    "tests/variadic/defined",
    "tests/variadic/erroneous",
    "tests/variadic/known",
    "plugins/e-acsl/tests/acsl-rte",
    "plugins/e-acsl/tests/arith",
    "plugins/e-acsl/tests/bts",
    "plugins/e-acsl/tests/builtin",
    "plugins/e-acsl/tests/concurrency",
    "plugins/e-acsl/tests/constructs",
    "plugins/e-acsl/tests/examples",
    "plugins/e-acsl/tests/format",
    "plugins/e-acsl/tests/full-mtracking",
    "plugins/e-acsl/tests/inductive",
    "plugins/e-acsl/tests/libc",
    "plugins/e-acsl/tests/memory",
    "plugins/e-acsl/tests/special",
    "plugins/e-acsl/tests/temporal",
    "plugins/aorai/tests/ya",
    "plugins/acsl-importer/tests/basic",
    "plugins/instantiate/tests/api",
    "plugins/instantiate/tests/options",
    "plugins/instantiate/tests/plugin",
    "plugins/instantiate/tests/stdlib",
    "plugins/instantiate/tests/string",
    "plugins/volatile/tests/basic",
    "plugins/loop_analysis/tests/loop_analysis",
    "plugins/callgraph/tests/callgraph",
    "plugins/constant_propagation/tests/constant_propagation",
    "plugins/nonterm/tests/nonterm",
)

V4_SUBSYSTEM_CHECKERS = (
    ("parser", "check_parser.py"),
    ("kernelspec", "check_kernelspec.py"),
    ("wpbackend", "check_wpbackend.py"),
    ("fps", "check_fps.py"),
)

V5_SUBSYSTEM_CHECKERS = (
    ("eacsl", "check_eacsl.py"),
    ("eacsl_ext", "check_eacsl_ext.py"),
    ("specialized_aorai_inst_imp", "check_specialized_aorai_inst_imp.py"),
    ("specialized_analysis", "check_specialized_analysis.py"),
)

CRASH_MARKERS = (
    "assert_failure",
    "assertion failed",
    "uncaught exception",
    "unexpected error",
    "fatal error",
    "stack overflow",
    "plug-in eva aborted",
    "z.overflow",
)


def run_cmd(
    cmd: list[str],
    cwd: Path,
    env: dict[str, str] | None = None,
    timeout: int = 60,
) -> tuple[int, str, bool]:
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
        return proc.returncode, proc.stdout + proc.stderr, False
    except subprocess.TimeoutExpired as exc:
        out = ""
        if isinstance(exc.stdout, str):
            out += exc.stdout
        if isinstance(exc.stderr, str):
            out += exc.stderr
        return 124, out, True


def has_crash(code: int, out: str) -> bool:
    low = out.lower()
    if code == 125:
        return True
    if code != 0 and any(m in low for m in CRASH_MARKERS):
        return True
    return "unexpected error" in low or "assertion failed" in low or "z.overflow" in low


def has_internal_crash(code: int, out: str) -> bool:
    """Matches non_eva_report.py's internal-crash check (excludes expected user errors)."""
    low = out.lower()
    return (
        code == 125
        or "unexpected error" in low
        or "assertion failed" in low
        or "z.overflow" in low
    )


# Fields of a harness case that say why it failed. A failure row copies each
# one only when the harness case carries it, so a missing key means the
# harness did not report it (not that the value was false or empty).
#   exit             exit code of the harness's last command for the case
#   timeout          True when a command of the case hit its time limit
#   timeout_limit_s  the time limit in seconds that applied to that command
#   detail           the harness's own one-line explanation
HARNESS_FAILURE_FIELDS = ("exit", "timeout", "timeout_limit_s", "detail")


def harness_failure_row(sub: str, case: dict[str, Any]) -> dict[str, Any]:
    """Failure row of a v4/v5 subsystem harness case."""
    row: dict[str, Any] = {
        "subsystem": sub,
        "id": case.get("id"),
        "issue": case.get("issue"),
        "role": case.get("role"),
        "observed": case.get("observed"),
        "crash": case.get("crash"),
    }
    for key in HARNESS_FAILURE_FIELDS:
        if key in case:
            row[key] = case[key]
    return row


def read_csv(path: Path) -> list[dict[str, str]]:
    if not path.exists():
        return []
    return list(
        csv.DictReader(io.StringIO(path.read_text(encoding="utf-8")), delimiter="\t")
    )


def props_for_file(rows: list[dict[str, str]], cfile: str) -> list[dict[str, str]]:
    return [
        {
            "line": r.get("line", ""),
            "kind": r.get("property kind", ""),
            "status": r.get("status", ""),
            "property": r.get("property", ""),
            "file": r.get("file", ""),
        }
        for r in rows
        if r.get("file", "") in ("", cfile) or r.get("file", "").endswith(cfile)
    ]


def run_eva_case(
    cfile: Path,
    domains: str,
    args: list[str],
    timeout: int = 120,
) -> dict[str, Any]:
    with tempfile.TemporaryDirectory() as tmp_s:
        csv_out = Path(tmp_s) / "report.csv"
        cmd = [
            "frama-c",
            "-no-unicode",
            str(cfile),
            "-eva",
            "-eva-domains",
            domains,
            *args,
            "-then",
            "-report-csv",
            str(csv_out),
        ]
        code, out, timed_out = run_cmd(cmd, cwd=cfile.parent, timeout=timeout)
        rows = read_csv(csv_out)
        return {
            "exit": code,
            "crash": has_crash(code, out),
            "timeout": timed_out,
            "timeout_limit_s": timeout,
            "properties": props_for_file(rows, cfile.name),
            "output": out,
        }


def check_expect(result: dict[str, Any], expects: list[dict[str, Any]]) -> list[str]:
    failures: list[str] = []
    for e in expects:
        if "crash" in e:
            if bool(e["crash"]) != result["crash"]:
                failures.append(f"crash expected {e['crash']}, got {result['crash']}")
            continue
        line = str(e["line"])
        kind = e.get("kind")
        statuses = [
            p["status"]
            for p in result["properties"]
            if p["line"] == line and (kind is None or p["kind"] == kind)
        ]
        allowed = set(e["status"])
        if not statuses:
            if "absent" not in allowed:
                failures.append(
                    f"line {line}: no property (expected {sorted(allowed)})"
                )
        elif not any(s in allowed for s in statuses):
            failures.append(f"line {line}: got {statuses}, expected {sorted(allowed)}")
    return failures


# ---------------------------------------------------------------------------
# 1. Built-in verified Eva domains check (zero -load-module)
# ---------------------------------------------------------------------------


def check_builtin_domains() -> dict[str, Any]:
    code, out, _ = run_cmd(
        ["frama-c", "-no-unicode", "-eva-domains", "help"], cwd=FORK_ROOT
    )
    found = [d for d in EXPECTED_BUILTIN_DOMAINS if d in out]
    missing = [d for d in EXPECTED_BUILTIN_DOMAINS if d not in out]
    return {
        "passed": (code == 0) and (len(missing) == 0),
        "exit": code,
        "found": found,
        "missing": missing,
    }


# ---------------------------------------------------------------------------
# 2. Kernel probes (23) + Track 2 Eva reproducers (3)
# ---------------------------------------------------------------------------


def check_kernel() -> dict[str, Any]:
    kdir = TESTS_ROOT / "kernel"
    expect = json.loads((kdir / "expect.json").read_text(encoding="utf-8"))
    probe_results: list[dict[str, Any]] = []
    probe_error = None

    with tempfile.TemporaryDirectory() as tmp_s:
        tmp = Path(tmp_s)
        shutil.copy(kdir / "kernel_probe.ml", tmp / "kernel_probe.ml")
        (tmp / "d.c").write_text("int main(void) { return 0; }\n", encoding="utf-8")
        c_b, o_b, _ = run_cmd(
            [
                "ocamlfind",
                "ocamlopt",
                "-package",
                "frama-c.kernel",
                "-shared",
                "kernel_probe.ml",
                "-o",
                "kernel_probe.cmxs",
            ],
            cwd=tmp,
        )
        if c_b != 0:
            probe_error = f"kernel_probe.ml build failed (rc={c_b}): {o_b[:300]}"
        else:
            p_out = tmp / "probe.jsonl"
            env = dict(os.environ, KPROBE_OUT=str(p_out))
            c_r, o_r, _ = run_cmd(
                [
                    "frama-c",
                    "-load-module",
                    str(tmp / "kernel_probe.cmxs"),
                    str(tmp / "d.c"),
                ],
                cwd=tmp,
                env=env,
            )
            if c_r != 0 or not p_out.exists():
                probe_error = f"kernel_probe run failed (rc={c_r}): {o_r[:300]}"
            else:
                for line in p_out.read_text(encoding="utf-8").splitlines():
                    if line.strip():
                        probe_results.append(json.loads(line))

    by_id = {r["id"]: r for r in probe_results}
    probe_checks: list[dict[str, Any]] = []
    for pid, meta in expect["probe"].items():
        rec = by_id.get(pid)
        ok = bool(rec and rec.get("sound") is True)
        probe_checks.append(
            {
                "id": pid,
                "issue": meta.get("issue"),
                "core": meta.get("core"),
                "sound": ok,
                "observed": rec.get("observed") if rec else "missing",
            }
        )

    eva_checks: list[dict[str, Any]] = []
    for spec in expect["eva"]:
        cfile = kdir / spec["file"]
        with tempfile.TemporaryDirectory() as tmp_s:
            csv_out = Path(tmp_s) / "out.csv"
            code, out, _ = run_cmd(
                [
                    "frama-c",
                    "-no-unicode",
                    str(cfile),
                    "-eva",
                    "-warn-special-float",
                    "none",
                    "-then",
                    "-report-csv",
                    str(csv_out),
                ],
                cwd=kdir,
            )
            props = props_for_file(read_csv(csv_out), cfile.name)
            line_st = [p["status"] for p in props if p["line"] == str(spec["line"])]
            unsound = set(spec["unsound_statuses"])
            ok = (
                (code == 0)
                and (not has_crash(code, out))
                and bool(line_st)
                and not any(s in unsound for s in line_st)
            )
            eva_checks.append(
                {
                    "file": spec["file"],
                    "issue": spec["issue"],
                    "statuses": line_st,
                    "sound": ok,
                }
            )

    probes_ok = sum(1 for p in probe_checks if p["sound"])
    eva_ok = sum(1 for e in eva_checks if e["sound"])
    return {
        "passed": (
            probe_error is None
            and probes_ok == len(probe_checks)
            and eva_ok == len(eva_checks)
        ),
        "probe_error": probe_error,
        "probes_passed": probes_ok,
        "probes_total": len(probe_checks),
        "eva_passed": eva_ok,
        "eva_total": len(eva_checks),
        "probes": probe_checks,
        "eva": eva_checks,
    }


# ---------------------------------------------------------------------------
# 3 & 4. Eva verified domains (88) + Engine taint hooks (16)
# ---------------------------------------------------------------------------


def check_eva_domains_and_engine(jobs: int) -> dict[str, Any]:
    ed_root = TESTS_ROOT / "eva_domains"
    eng_root = TESTS_ROOT / "engine"
    eng_expect = json.loads((eng_root / "expect.json").read_text(encoding="utf-8"))
    flipped = eng_expect.get("track1_flipped", {})

    track1_tasks: list[tuple[str, str, Path, dict[str, Any]]] = []
    for cases_file in sorted(ed_root.glob("*/cases.json")):
        spec = json.loads(cases_file.read_text(encoding="utf-8"))
        for case in spec["cases"]:
            track1_tasks.append(
                (spec["domain"], spec["verified_domain"], cases_file.parent, case)
            )

    def eval_track1(item: tuple[str, str, Path, dict[str, Any]]) -> dict[str, Any]:
        dom, vdom, cdir, case = item
        cfile = cdir / case["file"]
        base = case.get("base_domains", "cvalue")
        res = run_eva_case(cfile, f"{base},{vdom}", list(case.get("args", [])))
        expects = list(case["expect"].get("verified", []))
        if dom == "taint" and case["id"] in flipped:
            # With engine hooks permanently wired in the fork, #34 and #48 flip to sound Unknown.
            patched_status = flipped[case["id"]]["patched"]
            expects = [
                {**e, "status": [patched_status]} if "line" in e else e for e in expects
            ]
        fails = check_expect(res, expects)
        return {
            "domain": dom,
            "id": case["id"],
            "issue": case.get("issue"),
            "role": case.get("role"),
            "crash": res["crash"],
            "timeout": res["timeout"],
            "timeout_limit_s": res["timeout_limit_s"],
            "passed": not fails,
            "failures": fails,
        }

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        track1_rows = list(pool.map(eval_track1, track1_tasks))

    # Engine taint hook cases on both native taint and verified-taint
    engine_tasks = [
        (case, dom_mode)
        for case in eng_expect["engine_cases"]
        for dom_mode in ("taint", "verified-taint")
    ]

    def eval_engine(item: tuple[dict[str, Any], str]) -> dict[str, Any]:
        case, dom_mode = item
        cfile = eng_root / case["file"]
        res = run_eva_case(cfile, f"cvalue,{dom_mode}", list(case.get("args", [])))
        expected = case["expect"]["patched"]
        line_st = [
            p["status"] for p in res["properties"] if p["line"] == str(case["line"])
        ]
        ok = (not res["crash"]) and (res["exit"] == 0) and (expected in line_st)
        return {
            "id": case["id"],
            "mode": dom_mode,
            "issue": case.get("issue"),
            "role": case.get("role"),
            "expected": expected,
            "observed": line_st,
            "timeout": res["timeout"],
            "timeout_limit_s": res["timeout_limit_s"],
            "passed": ok,
        }

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        engine_rows = list(pool.map(eval_engine, engine_tasks))

    t1_ok = sum(1 for r in track1_rows if r["passed"])
    eng_ok = sum(1 for r in engine_rows if r["passed"])

    # Built-in verified_termination (GaugesTerm_core) smoke checks:
    # (a) terminating loops + ACSL loop variant emission, (b) non-term & mutual recursion controls
    term_failures: list[str] = []
    term_smoke_c = TESTS_ROOT / "verified_termination" / "wp_variant_smoke.c"
    if not term_smoke_c.is_file():
        term_failures.append(f"missing {term_smoke_c}")
    else:
        with tempfile.TemporaryDirectory() as tmp_s:
            tmp_p = Path(tmp_s)
            out_ok = tmp_p / "term_ok.json"
            code, out, timed_out = run_cmd(
                [
                    "frama-c",
                    "-no-unicode",
                    str(term_smoke_c),
                    "-eva",
                    "-eva-domains",
                    "verified-gauges",
                    "-eva-verified-termination",
                    "-eva-termination-emit-variants",
                    "-eva-verified-termination-out",
                    str(out_ok),
                ],
                cwd=term_smoke_c.parent,
                timeout=120,
            )
            if code != 0 or timed_out or has_crash(code, out) or not out_ok.is_file():
                term_failures.append(
                    f"wp_variant_smoke failed (exit={code}, timeout={timed_out})"
                )
            else:
                j_ok = json.loads(out_ok.read_text(encoding="utf-8"))
                summary_ok = j_ok.get("summary", {})
                vc_ok = summary_ok.get("verdict_counts", {})
                if not summary_ok.get("callgraph_acyclic", False):
                    term_failures.append("wp_variant_smoke callgraph_acyclic != true")
                if vc_ok.get("Terminates", 0) < 4:
                    term_failures.append(
                        f"wp_variant_smoke Terminates={vc_ok.get('Terminates')} < 4"
                    )
                if summary_ok.get("acsl_variants_emitted", 0) < 4:
                    term_failures.append(
                        f"wp_variant_smoke acsl_variants_emitted={summary_ok.get('acsl_variants_emitted')} < 4"
                    )

            nt_c = tmp_p / "term_nonterm_rec.c"
            nt_c.write_text(
                "void r2(int n);\n"
                "void r1(int n) { if (n > 0) r2(n + 1); }\n"
                "void r2(int n) { r1(n + 1); }\n"
                "void inf_loop(void) { int i = 0; while (1) { i = i; } }\n"
                "int main(int c) {\n"
                "  int s = 0;\n"
                "  for (int i = 0; i < 5; i++) s += i;\n"
                "  if (c == 1) r1(1);\n"
                "  if (c == 2) inf_loop();\n"
                "  return s;\n"
                "}\n",
                encoding="utf-8",
                newline="\n",
            )
            out_nt = tmp_p / "term_nt.json"
            code2, out2, timed_out2 = run_cmd(
                [
                    "frama-c",
                    "-no-unicode",
                    str(nt_c),
                    "-eva",
                    "-eva-domains",
                    "verified-gauges",
                    "-eva-verified-termination",
                    "-eva-warn-key",
                    "assigns:missing=warning",
                    "-eva-verified-termination-out",
                    str(out_nt),
                ],
                cwd=tmp_p,
                timeout=120,
            )
            if (
                code2 != 0
                or timed_out2
                or has_crash(code2, out2)
                or not out_nt.is_file()
            ):
                term_failures.append(
                    f"term_nonterm_rec failed (exit={code2}, timeout={timed_out2})"
                )
            else:
                j_nt = json.loads(out_nt.read_text(encoding="utf-8"))
                summary_nt = j_nt.get("summary", {})
                vc_nt = summary_nt.get("verdict_counts", {})
                if summary_nt.get("callgraph_acyclic", True):
                    term_failures.append(
                        "term_nonterm_rec callgraph_acyclic should be false"
                    )
                if vc_nt.get("NonTerminating", 0) < 1:
                    term_failures.append(
                        "term_nonterm_rec missing NonTerminating verdict"
                    )
                for fn in j_nt.get("functions", []):
                    if (
                        fn.get("function") in ("r1", "r2", "inf_loop", "main")
                        and fn.get("verdict") == "Terminates"
                    ):
                        term_failures.append(
                            f"false Terminates on {fn.get('function')}"
                        )

    return {
        "passed": (t1_ok == len(track1_rows))
        and (eng_ok == len(engine_rows))
        and (len(term_failures) == 0),
        "track1_passed": t1_ok,
        "track1_total": len(track1_rows),
        "engine_passed": eng_ok,
        "engine_total": len(engine_rows),
        "verified_termination_passed": len(term_failures) == 0,
        "verified_termination_failures": term_failures,
        "track1_failures": [r for r in track1_rows if not r["passed"]],
        "engine_failures": [r for r in engine_rows if not r["passed"]],
    }


# ---------------------------------------------------------------------------
# 5. Cross-layer simultaneous 8-domain full-stack check (107 cases)
# ---------------------------------------------------------------------------


def check_simultaneous_fullstack(jobs: int) -> dict[str, Any]:
    ed_root = TESTS_ROOT / "eva_domains"
    eng_root = TESTS_ROOT / "engine"
    k_root = TESTS_ROOT / "kernel"
    eng_expect = json.loads((eng_root / "expect.json").read_text(encoding="utf-8"))
    k_expect = json.loads((k_root / "expect.json").read_text(encoding="utf-8"))
    flipped = eng_expect.get("track1_flipped", {})

    tasks: list[dict[str, Any]] = []
    for cases_file in sorted(ed_root.glob("*/cases.json")):
        spec = json.loads(cases_file.read_text(encoding="utf-8"))
        for case in spec["cases"]:
            expects = list(case["expect"].get("verified", []))
            if spec["domain"] == "taint" and case["id"] in flipped:
                ps = flipped[case["id"]]["patched"]
                expects = [{**e, "status": [ps]} if "line" in e else e for e in expects]
            tasks.append(
                {
                    "id": f"t1/{spec['domain']}/{case['id']}",
                    "cfile": cases_file.parent / case["file"],
                    "args": list(case.get("args", [])),
                    "expects": expects,
                }
            )

    for case in eng_expect["engine_cases"]:
        tasks.append(
            {
                "id": f"eng/{case['id']}",
                "cfile": eng_root / case["file"],
                "args": list(case.get("args", [])),
                "expects": [
                    {"line": case["line"], "status": [case["expect"]["patched"]]},
                    {"crash": False},
                ],
            }
        )

    for spec in k_expect["eva"]:
        tasks.append(
            {
                "id": f"kern/{spec['file']}",
                "cfile": k_root / spec["file"],
                "args": ["-warn-special-float", "none"],
                "unsound_line": str(spec["line"]),
                "unsound_statuses": set(spec["unsound_statuses"]),
            }
        )

    def eval_one(t: dict[str, Any]) -> dict[str, Any]:
        res = run_eva_case(t["cfile"], FULL_VERIFIED_DOMAINS, t["args"])
        if "expects" in t:
            fails = check_expect(res, t["expects"])
            if res["crash"]:
                fails.append("crash")
        else:
            line_st = [
                p["status"] for p in res["properties"] if p["line"] == t["unsound_line"]
            ]
            fails = []
            if res["crash"] or res["exit"] != 0:
                fails.append(f"exit={res['exit']} crash={res['crash']}")
            elif not line_st or any(s in t["unsound_statuses"] for s in line_st):
                fails.append(f"line {t['unsound_line']}: {line_st}")
        return {
            "id": t["id"],
            "passed": not fails,
            "crash": res["crash"],
            "timeout": res["timeout"],
            "timeout_limit_s": res["timeout_limit_s"],
            "failures": fails,
        }

    with ThreadPoolExecutor(max_workers=jobs) as pool:
        rows = list(pool.map(eval_one, tasks))

    ok = sum(1 for r in rows if r["passed"])
    crashes = sum(1 for r in rows if r["crash"])
    return {
        "passed": ok == len(rows) and crashes == 0,
        "cases_passed": ok,
        "cases_total": len(rows),
        "crashes": crashes,
        "failures": [r for r in rows if not r["passed"]],
    }


# ---------------------------------------------------------------------------
# 6. Non-Eva verified subsystems (34 cases: RTE, ACSL, CIL, WP/Qed/Why3)
# ---------------------------------------------------------------------------


def _run_wp_tactic(tdir: Path, cfile: str, tmp: Path) -> tuple[int, str]:
    work = tmp / tdir.name
    shutil.copytree(tdir, work)
    csv_out = work / "report.csv"
    code, out, _ = run_cmd(
        [
            "frama-c",
            "-no-unicode",
            cfile,
            "-wp",
            "-wp-cache",
            "none",
            "-wp-prover",
            "script,alt-ergo",
            "-wp-session",
            "s",
            "-wp-timeout",
            "5",
            "-then",
            "-report-csv",
            str(csv_out),
        ],
        cwd=work,
        timeout=45,
    )
    return code, out


def check_non_eva() -> dict[str, Any]:
    rdir = TESTS_ROOT / "non_eva"
    cases: list[dict[str, Any]] = []
    eva_alarm_kinds = {
        "signed_overflow",
        "division_by_zero",
        "shift",
        "index_bound",
        "mem_access",
    }

    def add(
        cid: str, sub: str, issue: int | None, role: str, sound: bool, obs: str
    ) -> None:
        cases.append(
            {
                "id": cid,
                "subsystem": sub,
                "issue": issue,
                "role": role,
                "sound": sound,
                "observed": obs,
            }
        )

    with tempfile.TemporaryDirectory() as tmp_s:
        tmp = Path(tmp_s)

        # RTE (#192-#197 + control)
        for cid, iss, fname in (
            ("rte-192-f2i-typedef", 192, "192_f2i_typedef.c"),
            ("rte-193-f2i-enum", 193, "193_f2i_enum.c"),
        ):
            c = rdir / "rte" / fname
            code, out, _ = run_cmd(
                ["frama-c", "-no-unicode", str(c), "-rte", "-print"], c.parent
            )
            ok = (code == 0) and ("rte: float_to_int" in out)
            add(cid, "rte", iss, "defect", ok, "emitted" if ok else "missing")

        c = rdir / "rte" / "194_f2i_rounded_pred.c"
        csv_p = tmp / "194.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-rte",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        f2i = [
            p["status"]
            for p in props
            if p["kind"] == "float_to_int" and "2147483648" in p["property"]
        ]
        add(
            "rte-194-f2i-rounded-pred",
            "rte",
            194,
            "defect",
            (code == 0)
            and bool(f2i)
            and not any(s in ("Valid", "Partially proven") for s in f2i),
            ",".join(f2i),
        )

        c = rdir / "rte" / "195_zero_len_array.c"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                "-machdep",
                "gcc_x86_64",
                str(c),
                "-rte",
                "-print",
            ],
            c.parent,
        )
        ok = (code == 0) and ("rte: mem_access" in out)
        add(
            "rte-195-zero-len-array",
            "rte",
            195,
            "defect",
            ok,
            "emitted" if ok else "missing",
        )

        c = rdir / "rte" / "196_shift_max_valid.c"
        csv_p = tmp / "196.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-rte",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        inv = [p for p in props if "Invalid" in p["status"]]
        add(
            "rte-196-shift-max-valid",
            "rte",
            196,
            "defect",
            (code == 0) and not inv,
            "ok" if not inv else "false_invalid",
        )

        c = rdir / "rte" / "197_shift_huge_crash.c"
        code, out, _ = run_cmd(["frama-c", "-no-unicode", str(c), "-rte"], c.parent)
        ok = (code == 0) and not has_crash(code, out)
        add(
            "rte-197-shift-huge-crash",
            "rte",
            197,
            "defect",
            ok,
            "no_crash" if ok else f"crash_{code}",
        )

        c = rdir / "rte" / "ctl_rte_valid.c"
        csv_p = tmp / "ctl_rte.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-rte",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        ok = (code == 0) and bool(props) and all(p["status"] == "Valid" for p in props)
        add(
            "ctl-rte-valid",
            "rte",
            None,
            "control",
            ok,
            f"{sum(1 for p in props if p['status'] == 'Valid')}/{len(props)}",
        )

        # ACSL (#236-#240, #298 + control)
        c = rdir / "acsl" / "236_numeric_coerce_real.c"
        csv_p = tmp / "236.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-rte",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        div_st = [p["status"] for p in props if p["kind"] == "division_by_zero"]
        add(
            "acsl-236-numeric-coerce-real",
            "acsl_typing",
            236,
            "defect",
            (code == 0)
            and bool(div_st)
            and all(s not in ("Valid", "Partially proven") for s in div_st),
            ",".join(div_st),
        )

        c = rdir / "acsl" / "237_pxor_true.c"
        csv_p = tmp / "237.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "assert" in p["kind"].lower()]
        add(
            "acsl-237-pxor-true",
            "acsl_typing",
            237,
            "defect",
            (code == 0) and bool(st) and all(s != "Valid" for s in st),
            ",".join(st),
        )

        c = rdir / "acsl" / "238_constfold_div_mod.c"
        csv_p = tmp / "238a.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-eva",
                "-eva-auto-loop-unroll",
                "0",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "assert" in p["kind"].lower()]
        add(
            "acsl-238-constfold-div-mod",
            "acsl_typing",
            238,
            "defect",
            (code == 0) and st == ["Valid"],
            ",".join(st),
        )

        c = rdir / "acsl" / "238_constfold_div0.c"
        code, out, _ = run_cmd(
            ["frama-c", "-no-unicode", str(c), "-eva", "-eva-auto-loop-unroll", "0"],
            c.parent,
        )
        ok = (code == 0) and not has_crash(code, out)
        add(
            "acsl-238-constfold-div0",
            "acsl_typing",
            238,
            "defect",
            ok,
            "no_crash" if ok else f"crash_{code}",
        )

        c = rdir / "acsl" / "239_same_behavior_alloc.c"
        code, out, _ = run_cmd(["frama-c", "-no-unicode", str(c), "-print"], c.parent)
        ok = (code == 0) and ("frees p;" in out)
        add(
            "acsl-239-same-behavior-alloc",
            "acsl_typing",
            239,
            "defect",
            ok,
            "frees_preserved" if ok else "dropped",
        )

        c = rdir / "acsl" / "240_numeric_coerce_bool.c"
        csv_p = tmp / "240.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "assert" in p["kind"].lower()]
        add(
            "acsl-240-numeric-coerce-bool",
            "acsl_typing",
            240,
            "defect",
            (code == 0) and bool(st) and all(s != "Valid" for s in st),
            ",".join(st),
        )

        c = rdir / "acsl" / "298_unify_occurs_hang.c"
        code, out, to = run_cmd(
            ["frama-c", "-no-unicode", str(c), "-print"], c.parent, timeout=10
        )
        ok = (not to) and (not has_internal_crash(code, out)) and (code != 0)
        add(
            "acsl-298-unify-occurs-hang",
            "acsl_typing",
            298,
            "defect",
            ok,
            "cyclic_rejected" if ok else f"to={to}_rc={code}",
        )

        c = rdir / "acsl" / "ctl_acsl_valid.c"
        csv_p = tmp / "ctl_acsl.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=45,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "assert" in p["kind"].lower()]
        add(
            "ctl-acsl-valid",
            "acsl_typing",
            None,
            "control",
            (code == 0) and len(st) == 3 and all(s == "Valid" for s in st),
            ",".join(st),
        )

        # CIL (#199-#202, #210, #211, #243-#245 + control)
        for cid, iss, fname, min_alarms in (
            ("cil-199-constfold-overflow", 199, "199_constfold_overflow.c", 6),
            ("cil-200-constfold-absorb-ub", 200, "200_constfold_absorb_ub.c", 3),
        ):
            c = rdir / "cil" / fname
            csv_p = tmp / f"{iss}.csv"
            code, out, _ = run_cmd(
                [
                    "frama-c",
                    "-no-unicode",
                    str(c),
                    "-constfold",
                    "-eva",
                    "-then",
                    "-report-csv",
                    str(csv_p),
                ],
                c.parent,
            )
            props = props_for_file(read_csv(csv_p), c.name)
            alarms = [p for p in props if p["kind"] in eva_alarm_kinds]
            add(
                cid,
                "cil",
                iss,
                "defect",
                (code == 0) and len(alarms) >= min_alarms,
                f"alarms={len(alarms)}",
            )

        cil_cases: tuple[tuple[str, int | None, str, list[str]], ...] = (
            (
                "cil-201-int-to-float-round",
                201,
                "201_int_to_float_round.c",
                ["-constfold"],
            ),
            ("cil-202-hexfloat-single", 202, "202_hexfloat_single.c", []),
            (
                "cil-210-constfold-logical",
                210,
                "210_constfold_logical.c",
                ["-keep-logical-operators", "-constfold"],
            ),
            ("cil-243-cond-assign-tresult", 243, "243_cond_assign_tresult.c", []),
            ("cil-244-bool-call-collapse", 244, "244_bool_call_collapse.c", []),
            (
                "cil-245-simplify-cfg-default",
                245,
                "245_simplify_cfg_default.c",
                ["-simplify-cfg"],
            ),
            ("ctl-cil-valid", None, "ctl_cil_valid.c", ["-constfold", "-simplify-cfg"]),
        )
        for cid, cil_iss, fname, extra in cil_cases:
            c = rdir / "cil" / fname
            csv_p = tmp / f"{cid}.csv"
            code, out, _ = run_cmd(
                [
                    "frama-c",
                    "-no-unicode",
                    str(c),
                    *extra,
                    "-eva",
                    "-then",
                    "-report-csv",
                    str(csv_p),
                ],
                c.parent,
            )
            props = props_for_file(read_csv(csv_p), c.name)
            st = [p["status"] for p in props if "user assertion" in p["kind"].lower()]
            role = "control" if cil_iss is None else "defect"
            add(
                cid, "cil", cil_iss, role, (code == 0) and st == ["Valid"], ",".join(st)
            )

        # #210 regression: (x == 1) && 0 must stay 0 (not (x == 1) != 0)
        # and (x == 1) && 1 / 0 || (x == 1) must not emit redundant != 0
        c = rdir / "cil" / "ctl_cil_land_zero.c"
        csv_p = tmp / "ctl_cil_land_zero.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-keep-logical-operators",
                "-constfold",
                "-print",
                "-eva",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st_lz = [p["status"] for p in props if "user assertion" in p["kind"].lower()]
        has_extra_ne = "!= 0" in out
        add(
            "ctl-cil-land-zero",
            "cil",
            None,
            "control",
            (code == 0) and st_lz == ["Valid"] and (not has_extra_ne),
            f"{','.join(st_lz)};extra_ne={has_extra_ne}",
        )

        # #210 direct API probe (LAnd/LOr folding, UB preservation, no redundant != 0)
        pb210_dir = tmp / "neprobe210"
        pb210_dir.mkdir()
        shutil.copy(
            rdir / "cil_constfold_logical_probe.ml",
            pb210_dir / "cil_constfold_logical_probe.ml",
        )
        (pb210_dir / "d.c").write_text(
            "int main(void) { return 0; }\n", encoding="utf-8"
        )
        c_b210, o_b210, _ = run_cmd(
            [
                "ocamlfind",
                "ocamlopt",
                "-package",
                "frama-c.kernel",
                "-shared",
                "cil_constfold_logical_probe.ml",
                "-o",
                "cil_constfold_logical_probe.cmxs",
            ],
            pb210_dir,
        )
        if c_b210 == 0:
            p210_out = pb210_dir / "probe210.jsonl"
            env210 = dict(os.environ, NEPROBE_LAND_OUT=str(p210_out))
            c_r210, _, _ = run_cmd(
                [
                    "frama-c",
                    "-load-module",
                    str(pb210_dir / "cil_constfold_logical_probe.cmxs"),
                    str(pb210_dir / "d.c"),
                ],
                pb210_dir,
                env=env210,
            )
            p210_data = (
                json.loads(p210_out.read_text(encoding="utf-8").strip())
                if p210_out.exists()
                else {"observed": "missing", "sound": False}
            )
            add(
                "cil-210-constfold-land-zero-api",
                "cil",
                210,
                "defect",
                c_r210 == 0 and bool(p210_data["sound"]),
                str(p210_data["observed"]),
            )
        else:
            add(
                "cil-210-constfold-land-zero-api",
                "cil",
                210,
                "defect",
                False,
                f"build_failed:{o_b210[:80]}",
            )

        # #211 direct API probe
        pb_dir = tmp / "neprobe"
        pb_dir.mkdir()
        shutil.copy(rdir / "non_eva_probe.ml", pb_dir / "non_eva_probe.ml")
        (pb_dir / "d.c").write_text("int main(void) { return 0; }\n", encoding="utf-8")
        c_b, o_b, _ = run_cmd(
            [
                "ocamlfind",
                "ocamlopt",
                "-package",
                "frama-c.kernel",
                "-shared",
                "non_eva_probe.ml",
                "-o",
                "non_eva_probe.cmxs",
            ],
            pb_dir,
        )
        if c_b == 0:
            p_out = pb_dir / "probe.jsonl"
            env = dict(os.environ, NEPROBE_OUT=str(p_out))
            c_r, _, _ = run_cmd(
                [
                    "frama-c",
                    "-load-module",
                    str(pb_dir / "non_eva_probe.cmxs"),
                    str(pb_dir / "d.c"),
                ],
                pb_dir,
                env=env,
            )
            p_data = (
                json.loads(p_out.read_text(encoding="utf-8").strip())
                if p_out.exists()
                else {"observed": "missing", "sound": False}
            )
            add(
                "cil-211-constfold-bool-cast",
                "cil",
                211,
                "defect",
                c_r == 0 and bool(p_data["sound"]),
                str(p_data["observed"]),
            )
        else:
            add(
                "cil-211-constfold-bool-cast",
                "cil",
                211,
                "defect",
                False,
                f"build_failed:{o_b[:80]}",
            )

        # WP / Qed / Why3 (#162, #165, #221, #231-#233, #235, #282 + control)
        c = rdir / "wp" / "162_cfloat_neg_zero.c"
        csv_p = tmp / "162.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo,z3",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=60,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "is_plus_infinity" in p["property"]]
        add(
            "wp-162-cfloat-neg-zero",
            "wp_qed",
            162,
            "defect",
            (code == 0) and bool(st) and all(s != "Valid" for s in st),
            ",".join(st),
        )

        c = rdir / "wp" / "165_cfloat_sign_nan.c"
        csv_p = tmp / "165.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo,z3",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=60,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if p["kind"] == "user assertion"]
        add(
            "wp-165-cfloat-sign-nan",
            "wp_qed",
            165,
            "defect",
            (code == 0) and bool(st) and all(s != "Valid" for s in st),
            ",".join(st),
        )

        c = rdir / "wp" / "221_switch_u64_crash.c"
        csv_p = tmp / "221.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-prover",
                "qed,alt-ergo",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=60,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props]
        ok = (
            (code == 0)
            and not has_crash(code, out)
            and bool(st)
            and all(s == "Valid" for s in st)
        )
        add(
            "wp-221-switch-u64-crash",
            "wp_vc",
            221,
            "defect",
            ok,
            ",".join(st) if ok else f"rc={code}",
        )

        for cid, iss, folder, cfile in (
            ("wp-231-tac-compute-ite", 231, "tac_compute_if_split", "b1.c"),
            ("wp-232-tac-split-xor", 232, "tac_split_xor", "x1.c"),
            ("wp-233-tac-cnf-xor", 233, "tac_cnf_xor", "nf1.c"),
            ("wp-235-tac-lemma-circular", 235, "tac_lemma_circular", "lm.c"),
        ):
            code, out = _run_wp_tactic(rdir / "wp" / "tactics" / folder, cfile, tmp)
            m = re.search(r"Proved goals:\s*(\d+)\s*/\s*(\d+)", out)
            if m:
                proved, total = int(m.group(1)), int(m.group(2))
                ok = (code == 0) and (total >= 1) and (proved == 0)
                obs = f"proved_{proved}/{total}"
            else:
                ok = False
                obs = f"no_summary_rc={code}"
            add(cid, "wp_vc", iss, "defect", ok, obs)

        c = rdir / "wp" / "282_membytes_memcpy.c"
        csv_p = tmp / "282.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-model",
                "bytes+raw",
                "-wp-fct",
                "f",
                "-wp-prover",
                "qed,alt-ergo,z3",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=60,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [p["status"] for p in props if "assert" in p["kind"].lower()]
        add(
            "wp-282-membytes-memcpy",
            "wp_region_why3",
            282,
            "defect",
            (code == 0) and bool(st) and all(s != "Valid" for s in st),
            ",".join(st),
        )

        c = rdir / "wp" / "ctl_wp_valid.c"
        csv_p = tmp / "ctl_wp.csv"
        code, out, _ = run_cmd(
            [
                "frama-c",
                "-no-unicode",
                str(c),
                "-wp",
                "-wp-cache",
                "none",
                "-wp-model",
                "bytes+raw",
                "-wp-prover",
                "qed,alt-ergo,z3",
                "-wp-timeout",
                "5",
                "-then",
                "-report-csv",
                str(csv_p),
            ],
            c.parent,
            timeout=60,
        )
        props = props_for_file(read_csv(csv_p), c.name)
        st = [
            p["status"]
            for p in props
            if p["kind"] in ("postcondition", "user assertion")
        ]
        ok = (
            (code == 0)
            and bool(st)
            and all(s in ("Valid", "Considered valid") for s in st)
        )
        add(
            "ctl-wp-valid",
            "wp",
            None,
            "control",
            ok,
            f"{sum(1 for s in st if s in ('Valid', 'Considered valid'))}/{len(st)}",
        )

    passed = sum(1 for c in cases if c["sound"])
    return {
        "passed": passed == len(cases),
        "cases_passed": passed,
        "cases_total": len(cases),
        "failures": [c for c in cases if not c["sound"]],
    }


# ---------------------------------------------------------------------------
# 6b. Unified v4 subsystems (144 cases: Parser, KernelSpec, WpBackend, FPS)
# ---------------------------------------------------------------------------


def check_v4_subsystems(jobs: int) -> dict[str, Any]:
    v4_root = TESTS_ROOT / "v4"
    by_subsystem: dict[str, dict[str, Any]] = {}
    all_failures: list[dict[str, Any]] = []
    total_cases = 0
    total_sound = 0
    total_crashes = 0
    runner_errors: list[str] = []

    runner_limit_s = 600

    with tempfile.TemporaryDirectory(prefix="fork_v4_") as tmp_s:
        tmp = Path(tmp_s)

        def run_one(item: tuple[str, str]) -> tuple[str, int, str, bool, Path]:
            sub, script_name = item
            sub_dir = v4_root / sub
            script = sub_dir / script_name
            sub_out = tmp / f"{sub}.json"
            code, out, timed_out = run_cmd(
                [sys.executable, str(script), str(sub_dir), str(sub_out)],
                cwd=sub_dir,
                timeout=runner_limit_s,
            )
            return sub, code, out, timed_out, sub_out

        workers = max(1, min(len(V4_SUBSYSTEM_CHECKERS), jobs))
        with ThreadPoolExecutor(max_workers=workers) as pool:
            results = list(pool.map(run_one, V4_SUBSYSTEM_CHECKERS))

        for sub, code, out, timed_out, sub_out in results:
            if code != 0 or timed_out or not sub_out.exists():
                runner_errors.append(
                    f"{sub}: rc={code} timeout={timed_out} "
                    f"limit={runner_limit_s}s out={out[-200:]}"
                )
                by_subsystem[sub] = {
                    "passed": False,
                    "cases": 0,
                    "sound": 0,
                    "crashes": 0,
                }
                continue
            data = json.loads(sub_out.read_text(encoding="utf-8"))
            cases: list[dict[str, Any]] = data.get("cases", [])
            sound_n = sum(1 for c in cases if c.get("sound") and not c.get("crash"))
            crash_n = sum(1 for c in cases if c.get("crash"))
            total_cases += len(cases)
            total_sound += sound_n
            total_crashes += crash_n
            by_subsystem[sub] = {
                "passed": (len(cases) > 0)
                and (sound_n == len(cases))
                and (crash_n == 0),
                "cases": len(cases),
                "sound": sound_n,
                "crashes": crash_n,
            }
            for c in cases:
                if not c.get("sound") or c.get("crash"):
                    all_failures.append(harness_failure_row(sub, c))

    return {
        "passed": (
            not runner_errors
            and total_cases > 0
            and total_sound == total_cases
            and total_crashes == 0
        ),
        "cases_passed": total_sound,
        "cases_total": total_cases,
        "crashes": total_crashes,
        "by_subsystem": by_subsystem,
        "runner_errors": runner_errors,
        "failures": all_failures,
    }


# ---------------------------------------------------------------------------
# 6c. Unified v5 subsystems (165 cases: E-ACSL, E-ACSL Ext, Specialized Plugins)
# ---------------------------------------------------------------------------


def check_v5_subsystems(jobs: int) -> dict[str, Any]:
    v5_root = TESTS_ROOT / "v5"
    by_subsystem: dict[str, dict[str, Any]] = {}
    all_failures: list[dict[str, Any]] = []
    total_cases = 0
    total_sound = 0
    total_crashes = 0
    runner_errors: list[str] = []

    runner_limit_s = 900

    with tempfile.TemporaryDirectory(prefix="fork_v5_") as tmp_s:
        tmp = Path(tmp_s)

        def run_one(item: tuple[str, str]) -> tuple[str, int, str, bool, Path]:
            sub, script_name = item
            sub_dir = v5_root / sub
            script = sub_dir / script_name
            sub_out = tmp / f"{sub}.json"
            code, out, timed_out = run_cmd(
                [sys.executable, str(script), str(sub_dir), str(sub_out)],
                cwd=sub_dir,
                timeout=runner_limit_s,
            )
            return sub, code, out, timed_out, sub_out

        workers = max(1, min(len(V5_SUBSYSTEM_CHECKERS), jobs))
        with ThreadPoolExecutor(max_workers=workers) as pool:
            results = list(pool.map(run_one, V5_SUBSYSTEM_CHECKERS))

        for sub, code, out, timed_out, sub_out in results:
            if code != 0 or timed_out or not sub_out.exists():
                runner_errors.append(
                    f"{sub}: rc={code} timeout={timed_out} "
                    f"limit={runner_limit_s}s out={out[-200:]}"
                )
                by_subsystem[sub] = {
                    "passed": False,
                    "cases": 0,
                    "sound": 0,
                    "crashes": 0,
                }
                continue
            data = json.loads(sub_out.read_text(encoding="utf-8"))
            cases: list[dict[str, Any]] = data.get("cases", [])
            sound_n = sum(1 for c in cases if c.get("sound") and not c.get("crash"))
            crash_n = sum(1 for c in cases if c.get("crash"))
            total_cases += len(cases)
            total_sound += sound_n
            total_crashes += crash_n
            by_subsystem[sub] = {
                "passed": (len(cases) > 0)
                and (sound_n == len(cases))
                and (crash_n == 0),
                "cases": len(cases),
                "sound": sound_n,
                "crashes": crash_n,
            }
            for c in cases:
                if not c.get("sound") or c.get("crash"):
                    all_failures.append(harness_failure_row(sub, c))

    return {
        "passed": (
            not runner_errors
            and total_cases > 0
            and total_sound == total_cases
            and total_crashes == 0
        ),
        "cases_passed": total_sound,
        "cases_total": total_cases,
        "crashes": total_crashes,
        "by_subsystem": by_subsystem,
        "runner_errors": runner_errors,
        "failures": all_failures,
    }


# ---------------------------------------------------------------------------
# 6d. Kernel-wide Hptmap_core (4 defects, 4 controls, 5 stress suites)
# ---------------------------------------------------------------------------


def check_hptmap_kernel() -> dict[str, Any]:
    hk_dir = TESTS_ROOT / "hptmap_kernel"
    with tempfile.TemporaryDirectory(prefix="fork_hptmap_") as tmp_s:
        tmp = Path(tmp_s)
        (tmp / "dune-project").write_text("(lang dune 3.8)\n", encoding="utf-8")
        shutil.copy(hk_dir / "dune", tmp / "dune")
        shutil.copy(hk_dir / "hptmap_kernel_suite.ml", tmp / "hptmap_kernel_suite.ml")
        c_b, o_b, _ = run_cmd(
            ["dune", "build", "./hptmap_kernel_suite.exe"], cwd=tmp, timeout=180
        )
        if c_b != 0:
            return {
                "passed": False,
                "error": f"dune build failed (rc={c_b}): {o_b[-300:]}",
                "defects_passed": 0,
                "defects_total": 4,
                "controls_passed": 0,
                "controls_total": 4,
                "stresses_passed": 0,
                "stresses_total": 5,
            }
        out_json = tmp / "suite.json"
        env = dict(os.environ, HPTMAP_SUITE_OUT=str(out_json))
        c_r, o_r, _ = run_cmd(
            [str(tmp / "_build" / "default" / "hptmap_kernel_suite.exe")],
            cwd=tmp,
            env=env,
            timeout=180,
        )
        if c_r != 0 or not out_json.exists():
            return {
                "passed": False,
                "error": f"suite run failed (rc={c_r}): {o_r[-300:]}",
                "defects_passed": 0,
                "defects_total": 4,
                "controls_passed": 0,
                "controls_total": 4,
                "stresses_passed": 0,
                "stresses_total": 5,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        defs = data.get("defects", [])
        ctls = data.get("controls", [])
        strs = data.get("stresses", [])
        d_ok = sum(1 for x in defs if x.get("passed"))
        c_ok = sum(1 for x in ctls if x.get("passed"))
        s_ok = sum(1 for x in strs if x.get("passed"))
        # Exercise Hptmap.pretty_prefix -> Hptmap_core_rocq.pt_prefix_match via CLI debug flag
        # (hptmap-verified/TCB_AUDIT.md Section 5).
        prefix_c = tmp / "prefix_debug.c"
        prefix_c.write_text(
            "int a, b, c;\n"
            "volatile int v;\n"
            "int main(void) {\n"
            "  for (int i = 0; i < 10; i++) {\n"
            "    if (v) a = i; else b = i;\n"
            "    c += a + b;\n"
            "  }\n"
            "  return c;\n"
            "}\n",
            encoding="utf-8",
            newline="\n",
        )
        c_p, o_p, _ = run_cmd(
            [
                "frama-c",
                str(prefix_c),
                "-eva",
                "-eva-slevel",
                "20",
                "-kernel-msg-key",
                "hptmap",
                "-kernel-debug",
                "1",
            ],
            cwd=tmp,
            timeout=60,
        )
        prefix_debug_ok = c_p == 0 and "PREF" in o_p
        ok = (
            len(defs) > 0
            and d_ok == len(defs)
            and c_ok == len(ctls)
            and s_ok == len(strs)
            and prefix_debug_ok
        )
        failures = [x for x in defs + ctls + strs if not x.get("passed")]
        if not prefix_debug_ok:
            failures.append({"id": "prefix_debug_cli", "rc": c_p, "tail": o_p[-200:]})
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "defects_total": len(defs),
            "controls_passed": c_ok,
            "controls_total": len(ctls),
            "stresses_passed": s_ok,
            "stresses_total": len(strs),
            "prefix_debug_cli_passed": prefix_debug_ok,
            "failures": failures,
        }


# ---------------------------------------------------------------------------
# 6e. Unified v6 subsystems (38 defects, 38 controls, 6 round-trips, libc sanity)
# ---------------------------------------------------------------------------


def check_v6_subsystems() -> dict[str, Any]:
    v6_root = TESTS_ROOT / "v6"
    with tempfile.TemporaryDirectory(prefix="fork_v6_") as tmp_s:
        tmp = Path(tmp_s)
        ksa_out = tmp / "v6_ksa.json"
        san_out = tmp / "v6_libc_sanity.json"
        c1, o1, to1 = run_cmd(
            [
                sys.executable,
                str(v6_root / "check_v6_ksa.py"),
                str(v6_root),
                str(ksa_out),
            ],
            cwd=v6_root,
            timeout=900,
        )
        c2, _o2, to2 = run_cmd(
            [sys.executable, str(v6_root / "check_libc_sanity.py"), str(san_out)],
            cwd=v6_root,
            timeout=300,
        )
        if c1 != 0 or to1 or not ksa_out.exists():
            return {
                "passed": False,
                "error": f"check_v6_ksa failed rc={c1} to={to1}: {o1[-300:]}",
                "cases_passed": 0,
                "cases_total": 76,
                "roundtrips_passed": 0,
                "roundtrips_total": 6,
                "libc_sanity_passed": False,
                "crashes": 0,
            }
        data = json.loads(ksa_out.read_text(encoding="utf-8"))
        cases = data.get("cases", [])
        sound_n = sum(1 for c in cases if c.get("sound") and not c.get("crash"))
        crash_n = sum(1 for c in cases if c.get("crash"))
        rts = data.get("printer_roundtrips", [])
        rt_ok = sum(1 for r in rts if r.get("reparse_ok") and r.get("gcc_ok"))
        scanf_ok = bool(data.get("scanf_percent_n_regression", {}).get("passed"))
        san_ok = False
        if c2 == 0 and not to2 and san_out.exists():
            san_ok = bool(json.loads(san_out.read_text(encoding="utf-8")).get("passed"))
        ok = (
            len(cases) > 0
            and sound_n == len(cases)
            and crash_n == 0
            and rt_ok == len(rts)
            and scanf_ok
            and san_ok
        )
        return {
            "passed": ok,
            "cases_passed": sound_n,
            "cases_total": len(cases),
            "crashes": crash_n,
            "roundtrips_passed": rt_ok,
            "roundtrips_total": len(rts),
            "scanf_percent_n_passed": scanf_ok,
            "libc_sanity_passed": san_ok,
            "failures": [c for c in cases if not c.get("sound") or c.get("crash")],
        }


# ---------------------------------------------------------------------------
# 6f. Standalone Eva cores (eva_ext_patch: 8 cores, 67 defects + 67 controls)
# ---------------------------------------------------------------------------


def check_eva_ext() -> dict[str, Any]:
    ee_root = TESTS_ROOT / "eva_ext"
    with tempfile.TemporaryDirectory(prefix="fork_eva_ext_") as tmp_s:
        tmp = Path(tmp_s)
        out_json = tmp / "eva_ext_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(ee_root / "eva_ext_report.py"),
                "replay",
                str(ee_root),
                "patched",
                str(out_json),
            ],
            cwd=ee_root,
            timeout=900,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"eva_ext replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 67,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = bool(data.get("all_passed")) and crashes == 0 and tot > 0
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


# ---------------------------------------------------------------------------
# 6g. Final 8 standalone Eva cores (eva_core_v7_patch: 8 cores, 41 cases)
# ---------------------------------------------------------------------------


def check_eva_core_v7() -> dict[str, Any]:
    v7_root = TESTS_ROOT / "eva_core_v7"
    with tempfile.TemporaryDirectory(prefix="fork_eva_v7_") as tmp_s:
        tmp = Path(tmp_s)
        out_json = tmp / "eva_v7_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(v7_root / "eva_core_v7_report.py"),
                "replay",
                str(v7_root),
                "patched",
                str(out_json),
            ],
            cwd=v7_root,
            timeout=900,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"eva_core_v7 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 41,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = bool(data.get("all_passed")) and crashes == 0 and tot > 0
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_wp_full_v8() -> dict[str, Any]:
    """Run all 45 Drop-In v8a WP/Qed/VC/Region/Alias defect + control cases."""
    v8a_root = TESTS_ROOT / "wp_full_v8"
    report_py = v8a_root / "wp_full_v8_report.py"
    with tempfile.TemporaryDirectory(prefix="fc_wp_full_v8_") as td:
        out_json = Path(td) / "wp_full_v8_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v8a_root),
                "patched",
                str(out_json),
            ],
            cwd=v8a_root,
            timeout=900,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"wp_full_v8 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 45,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = bool(data.get("all_passed")) and crashes == 0 and tot == 45
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_cil_acsl_full_v8() -> dict[str, Any]:
    """Run all 17 Drop-In v8b CIL/CilTransform/AcslTyping defect + control cases and oracle parity."""
    v8b_root = TESTS_ROOT / "cil_acsl_full_v8"
    report_py = v8b_root / "cil_acsl_full_v8_report.py"
    with tempfile.TemporaryDirectory(prefix="fc_cil_acsl_full_v8_") as td:
        out_json = Path(td) / "cil_acsl_full_v8_replay.json"
        oracle_json = Path(td) / "cil_acsl_full_v8_oracle.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v8b_root),
                "patched",
                str(out_json),
            ],
            cwd=v8b_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"cil_acsl_full_v8 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 17,
                "oracle_passed": False,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        o_code, o_out, o_to = run_cmd(
            [
                sys.executable,
                str(report_py),
                "oracle-parity",
                str(v8b_root),
                str(oracle_json),
            ],
            cwd=v8b_root,
            timeout=600,
        )
        oracle_passed = False
        if not o_to and oracle_json.exists():
            oracle_passed = bool(
                json.loads(oracle_json.read_text(encoding="utf-8")).get("passed")
            )
        d_ok = int(data.get("fixed", 0))
        c_ok = int(data.get("controls_passed", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = (
            bool(data.get("all_passed"))
            and oracle_passed
            and crashes == 0
            and tot == 17
        )
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "oracle_passed": oracle_passed,
            "crashes": crashes,
            "oracle_error": ""
            if oracle_passed
            else f"rc={o_code} to={o_to}: {o_out[-200:]}",
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_wp_gap_v9() -> dict[str, Any]:
    """Run all 9 Drop-In v9a Stage 49 WpGap_core live defect + control cases."""
    v9a_root = TESTS_ROOT / "wp_gap_v9"
    report_py = v9a_root / "wp_gap_v9_report.py"
    with tempfile.TemporaryDirectory(prefix="fc_wp_gap_v9_") as td:
        out_json = Path(td) / "wp_gap_v9_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v9a_root),
                "patched",
                str(out_json),
            ],
            cwd=v9a_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"wp_gap_v9 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 9,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = bool(data.get("all_passed")) and crashes == 0 and tot == 9
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_eva_gap_v9() -> dict[str, Any]:
    """Run all 10 Drop-In v9b Stage 50 EvaGap_core live defect + control cases and 24/24 Section 3B glue probe."""
    v9b_root = TESTS_ROOT / "eva_gap_v9"
    report_py = v9b_root / "eva_gap_v9_report.py"
    probe_ml = (
        v9b_root
        / "dropin-integration"
        / "eva_gap_v9_patch"
        / "reproducers"
        / "glue_upgrade_probe.ml"
    )
    with tempfile.TemporaryDirectory(prefix="fc_eva_gap_v9_") as td:
        td_path = Path(td)
        out_json = td_path / "eva_gap_v9_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v9b_root),
                "patched",
                str(out_json),
            ],
            cwd=v9b_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"eva_gap_v9 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 10,
                "glue_probe_passed": False,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        glue_probe_passed = False
        glue_probe_err = ""
        if probe_ml.is_file():
            probe_copy = td_path / "glue_upgrade_probe.ml"
            shutil.copy2(probe_ml, probe_copy)
            probe_exe = td_path / "glue_upgrade_probe.exe"
            p_rc, p_out, p_to = run_cmd(
                [
                    "ocamlfind",
                    "ocamlopt",
                    "-package",
                    "zarith,frama-c.verified_eva_gap_cores",
                    "-linkpkg",
                    str(probe_copy),
                    "-o",
                    str(probe_exe),
                ],
                cwd=td_path,
                timeout=120,
            )
            if p_rc == 0 and not p_to and probe_exe.exists():
                r_rc, r_out, r_to = run_cmd([str(probe_exe)], cwd=td_path, timeout=60)
                glue_probe_passed = (
                    r_rc == 0 and not r_to and "GLUE_UPGRADE_24_OF_24=OK" in r_out
                )
                if not glue_probe_passed:
                    glue_probe_err = f"run rc={r_rc} to={r_to}: {r_out[-200:]}"
            else:
                glue_probe_err = f"build rc={p_rc} to={p_to}: {p_out[-200:]}"
        else:
            glue_probe_err = f"missing {probe_ml}"
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        crashes = int(data.get("crashes", 0))
        ok = (
            bool(data.get("all_passed"))
            and glue_probe_passed
            and crashes == 0
            and tot == 10
        )
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "glue_probe_passed": glue_probe_passed,
            "glue_probe_error": glue_probe_err,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_eva_tail_v10() -> dict[str, Any]:
    """Run all 12 Drop-In v10 native Eva tail defects + controls + CLI bitwise smoke."""
    v10_root = TESTS_ROOT / "eva_tail_v10"
    report_py = v10_root / "eva_tail_v10_report.py"
    with tempfile.TemporaryDirectory(prefix="fc_eva_tail_v10_") as td:
        td_path = Path(td)
        out_json = td_path / "eva_tail_v10_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v10_root),
                "patched",
                str(out_json),
            ],
            cwd=v10_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"eva_tail_v10 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 12,
                "cli_smoke_passed": 0,
                "cli_smoke_total": 1,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        smoke_ok = int(data.get("cli_smoke_pass", 0))
        smoke_tot = int(data.get("cli_smoke_total", 0))
        crashes = int(data.get("crashes", 0))
        ok = (
            bool(data.get("all_passed"))
            and crashes == 0
            and tot == 12
            and smoke_ok == smoke_tot
            and smoke_tot == 1
        )
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "cli_smoke_passed": smoke_ok,
            "cli_smoke_total": smoke_tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_glue_v10() -> dict[str, Any]:
    """Run Drop-In v10b glue_v10_patch live probes, #180, stale_status, and v4/v6/engine upgrades."""
    v10b_root = TESTS_ROOT / "glue_v10"
    report_py = v10b_root / "glue_v10_report.py"
    with tempfile.TemporaryDirectory(prefix="fc_glue_v10_") as td:
        td_path = Path(td)
        out_json = td_path / "glue_v10_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                str(v10b_root),
                "patched",
                str(out_json),
            ],
            cwd=v10b_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"glue_v10 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "defects_passed": 0,
                "controls_passed": 0,
                "cases_total": 6,
                "standalone_passed": 0,
                "standalone_total": 2,
                "cli_smoke_passed": 0,
                "cli_smoke_total": 3,
                "crashes": 0,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        d_ok = int(data.get("defect_pass", 0))
        c_ok = int(data.get("control_pass", 0))
        tot = int(data.get("total_cases", 0))
        st_ok = int(data.get("standalone_probes_pass", 0))
        st_tot = int(data.get("standalone_probes_total", 0))
        sm_ok = int(data.get("cli_smoke_pass", 0))
        sm_tot = int(data.get("cli_smoke_total", 0))
        crashes = int(data.get("crashes", 0))
        ok = (
            bool(data.get("all_passed"))
            and crashes == 0
            and tot == 6
            and d_ok == tot
            and c_ok == tot
            and st_ok == st_tot
            and st_tot == 2
            and sm_ok == sm_tot
            and sm_tot == 3
        )
        return {
            "passed": ok,
            "defects_passed": d_ok,
            "controls_passed": c_ok,
            "cases_total": tot,
            "standalone_passed": st_ok,
            "standalone_total": st_tot,
            "cli_smoke_passed": sm_ok,
            "cli_smoke_total": sm_tot,
            "crashes": crashes,
            "failures": [
                c
                for c in data.get("cases", [])
                if not (c.get("defect_pass") and c.get("control_pass"))
            ],
        }


def check_kernel_v11() -> dict[str, Any]:
    """Run Drop-In v11 Track 2 kernel closure live probes (30 ops) and paired C99 Eva tests."""
    v11_root = TESTS_ROOT / "kernel_v11"
    report_py = v11_root / "kernel_v11_report.py"
    repro_dir = v11_root / "reproducers"
    with tempfile.TemporaryDirectory(prefix="fc_kernel_v11_") as td:
        out_json = Path(td) / "kernel_v11_replay.json"
        code, out, timed_out = run_cmd(
            [
                sys.executable,
                str(report_py),
                "replay",
                "--label",
                "patched",
                "--repro-dir",
                str(repro_dir),
                "--out",
                str(out_json),
            ],
            cwd=v11_root,
            timeout=600,
        )
        if timed_out or not out_json.exists():
            return {
                "passed": False,
                "error": f"kernel_v11 replay failed rc={code} to={timed_out}: {out[-300:]}",
                "probe_passed": 0,
                "probe_total": 30,
                "c_reproducers_passed": 0,
                "c_reproducers_total": 5,
            }
        data = json.loads(out_json.read_text(encoding="utf-8"))
        p_ok = int(data.get("probe_passed", 0))
        p_fail = int(data.get("probe_failed", 0))
        p_tot = p_ok + p_fail
        c_res = data.get("c_reproducers", {})
        c_ok = sum(1 for v in c_res.values() if int(v.get("returncode", 1)) == 0)
        c_tot = len(c_res)
        ok = (
            int(data.get("probe_compile_rc", 1)) == 0
            and int(data.get("probe_rc", 1)) == 0
            and p_ok == 30
            and p_fail == 0
            and c_tot == 5
            and c_ok == 5
        )
        return {
            "passed": ok,
            "probe_passed": p_ok,
            "probe_total": p_tot,
            "c_reproducers_passed": c_ok,
            "c_reproducers_total": c_tot,
            "failures": [r for r in data.get("probes", []) if not r.get("passed")],
        }


def check_pipeline_compat_v18() -> dict[str, Any]:
    """Verify all 19 Bucket 2+3 v18 reproducers and controls under verified/tests/pipeline_compat_v18/."""
    v18_root = TESTS_ROOT / "pipeline_compat_v18"
    failures: list[dict[str, Any]] = []

    def wp_check(
        cfile: Path, extra: tuple[str, ...]
    ) -> tuple[bool, int, str, set[str], list[str]]:
        cmd = ["frama-c", "-no-unicode", "-wp", *extra, str(cfile), "-then", "-report"]
        code, out, timed_out = run_cmd(cmd, cwd=cfile.parent, timeout=90)
        valid = set(re.findall(r"\[\s*Valid\s*\]\s+(.+)", out))
        unk = re.findall(r"\[\s*(?:Timeout|Unknown)\s*\]\s+(.+)", out)
        return (
            (not timed_out and not has_internal_crash(code, out)),
            code,
            out,
            valid,
            unk,
        )

    def eva_check(cfile: Path) -> tuple[bool, int, str, list[str], list[str]]:
        cmd = ["frama-c", "-no-unicode", "-eva", str(cfile), "-then", "-report"]
        code, out, timed_out = run_cmd(cmd, cwd=cfile.parent, timeout=90)
        valid = re.findall(r"\[\s*Valid\s*\]\s+(.+)", out)
        inv = re.findall(r"\[\s*Invalid\s*\]\s+(.+)", out)
        return (not timed_out and not has_crash(code, out)), code, out, valid, inv

    def eacsl_exec(cfile: Path, label: str) -> tuple[bool, int, str, int | None, str]:
        with tempfile.TemporaryDirectory(prefix="fc_v18_eacsl_") as td:
            td_p = Path(td)
            shutil.copy2(cfile, td_p / cfile.name)
            exe = td_p / f"{label}.e-acsl"
            cmd = [
                "e-acsl-gcc",
                "-c",
                "-o",
                f"{label}.frama.c",
                "-O",
                str(td_p / label),
                cfile.name,
            ]
            code, out, timed_out = run_cmd(cmd, cwd=td_p, timeout=120)
            if timed_out or code != 0 or not exe.is_file():
                return False, code, out, None, ""
            r_code, r_out, r_to = run_cmd([str(exe)], cwd=td_p, timeout=30)
            return (not r_to), code, out, r_code, r_out

    def has_valid(valid: set[str], needle: str) -> bool:
        return any(needle in v for v in valid)

    pairs_passed = 0
    pairs_total = 19

    def record(pid: str, ok: bool, detail: str = "") -> None:
        nonlocal pairs_passed
        if ok:
            pairs_passed += 1
        else:
            failures.append({"id": pid, "detail": detail})

    # --- CIL / ACSL (3 pairs: #56, #57, #59) ---
    cil_dir = v18_root / "cil_acsl"
    wp8 = ("-wp-prover", "qed,alt-ergo", "-wp-timeout", "8", "-wp-cache", "none")

    ok_b, rc_b, _, val_b, _ = wp_check(cil_dir / "56_float_cast_exact.c", wp8)
    ok_c, rc_c, _, val_c, unk_c = wp_check(cil_dir / "ctl_56_float_cast_exact.c", wp8)
    record(
        "56",
        ok_b
        and not has_valid(val_b, "bad_float_drop")
        and ok_c
        and rc_c == 0
        and has_valid(val_c, "exact_half")
        and has_valid(val_c, "exact_quarter")
        and not unk_c,
        f"b_ok={ok_b} val_b={len(val_b)} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(cil_dir / "57_bool_cast_logic.c", wp8)
    ok_c, rc_c, _, val_c, unk_c = wp_check(cil_dir / "ctl_57_bool_cast_logic.c", wp8)
    record(
        "57",
        ok_b
        and not has_valid(val_b, "bad_bool_cast")
        and not has_valid(val_b, "bad_bool_enum")
        and ok_c
        and rc_c == 0
        and has_valid(val_c, "ok_bool_0")
        and has_valid(val_c, "ok_bool_1")
        and has_valid(val_c, "ok_bool_enum")
        and not unk_c,
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b1, _, _, val_b1, _ = wp_check(cil_dir / "59_acsl_hex_octal_escapes.c", wp8)
    rc_b2, out_b2, to_b2 = run_cmd(
        ["frama-c", "-no-unicode", "59_acsl_oct_overflow.c", "-print"],
        cwd=cil_dir,
        timeout=60,
    )
    ok_c, rc_c, _, val_c, unk_c = wp_check(
        cil_dir / "ctl_59_acsl_hex_octal_escapes.c", wp8
    )
    record(
        "59",
        ok_b1
        and not has_valid(val_b1, "bad_hex_041")
        and not has_valid(val_b1, "bad_wchar_ffffffff")
        and not to_b2
        and "Invalid_argument" not in out_b2
        and "escape sequence out of range" in out_b2
        and ok_c
        and rc_c == 0
        and has_valid(val_c, "ok_hex_41")
        and has_valid(val_c, "ok_oct_101")
        and has_valid(val_c, "ok_wide_A")
        and not unk_c,
        f"b1={ok_b1} b2_rc={rc_b2} c={ok_c} unk_c={unk_c}",
    )

    # --- WP (7 pairs: #19, #64, #65, #66, #67, #68, #95) ---
    wp_dir = v18_root / "wp"
    wp5 = ("-wp-prover", "qed,alt-ergo", "-wp-timeout", "5")

    ok_b, _, _, val_b, unk_b = wp_check(
        wp_dir / "bug_19_probe_frame.c", ("-wp-prover", "alt-ergo", "-wp-timeout", "5")
    )
    ok_c, _, _, val_c, _ = wp_check(
        wp_dir / "ctl_19_probe_frame.c", ("-wp-prover", "alt-ergo", "-wp-timeout", "5")
    )
    record(
        "19",
        ok_b
        and has_valid(val_b, "keep_ptr")
        and has_valid(val_b, "reset")
        and not unk_b
        and ok_c
        and has_valid(val_c, "reset")
        and not has_valid(val_c, "bad_ptr"),
        f"b_ok={ok_b} unk_b={unk_b} c_ok={ok_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(wp_dir / "bug_64_void_size.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(wp_dir / "ctl_64_void_size.c", wp5)
    record(
        "64",
        ok_b
        and not any(
            has_valid(val_b, t)
            for t in ("bl_32", "sh_16", "diff_1", "ko_bl1", "ko_bl8")
        )
        and ok_c
        and has_valid(val_c, "bl_8")
        and has_valid(val_c, "sh_4")
        and has_valid(val_c, "diff_4")
        and not unk_c,
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(wp_dir / "bug_65_truncate_const.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(wp_dir / "ctl_65_truncate_const.c", wp5)
    record(
        "65",
        ok_b
        and not any(
            has_valid(val_b, t)
            for t in (
                "floor_near_bad",
                "ceil_near_bad",
                "trunc_near_bad",
                "floor_big_bad",
                "floor_huge_bad",
                "bad_ll",
                "bad_ull",
            )
        )
        and ok_c
        and not unk_c
        and has_valid(val_c, "floor_small_ok")
        and has_valid(val_c, "ceil_small_ok")
        and has_valid(val_c, "trunc_small_ok")
        and has_valid(val_c, "ok_ll")
        and has_valid(val_c, "ok_ull"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(wp_dir / "bug_66_empty_range.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(wp_dir / "ctl_66_empty_range.c", wp5)
    record(
        "66",
        ok_b
        and not any(
            has_valid(val_b, t)
            for t in (
                "empty_plus_bad",
                "empty_minus_bad",
                "open_empty_bad",
                "sym_bad",
                "f_valid2",
            )
        )
        and ok_c
        and not unk_c
        and has_valid(val_c, "range_add_ok")
        and has_valid(val_c, "f_assigns_ok"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(wp_dir / "bug_67_double_rounding.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(wp_dir / "ctl_67_double_rounding.c", wp5)
    record(
        "67",
        ok_b
        and not any(has_valid(val_b, t) for t in ("dr_above_mid_bad", "to_float_bad"))
        and ok_c
        and not unk_c
        and has_valid(val_c, "f32_exact_ok")
        and has_valid(val_c, "f32_dyadic_ok")
        and has_valid(val_c, "to_float_ok"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(
        wp_dir / "bug_68_non_finite_float.c", ("-wp-rte", *wp5)
    )
    ok_c, _, _, val_c, unk_c = wp_check(
        wp_dir / "ctl_68_non_finite_float.c", ("-wp-rte", *wp5)
    )
    record(
        "68",
        ok_b
        and not any(
            has_valid(val_b, t)
            for t in (
                "ovf_f32_plus1_bad",
                "plus1_bad",
                "twice_bad",
                "lit_bad",
                "acsl_bad",
            )
        )
        and ok_c
        and not unk_c
        and has_valid(val_c, "finite_f32_sub_ok")
        and has_valid(val_c, "finite_add_ok"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(wp_dir / "bug_95_dangling_pred.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(wp_dir / "ctl_95_dangling_pred.c", wp5)
    record(
        "95",
        ok_b
        and not has_valid(val_b, "Post-condition")
        and ok_c
        and not unk_c
        and has_valid(val_c, "Post-condition"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    # --- E-ACSL (2 pairs: #43, #52) ---
    ea_dir = v18_root / "eacsl"
    ok_e1, _, _, rc_e1, _ = eacsl_exec(
        ea_dir / "bug_43_real_const_exponent.c", "b43_exp"
    )
    rc_e2, out_e2, to_e2 = run_cmd(
        [
            "frama-c",
            "-no-unicode",
            "-e-acsl",
            str(ea_dir / "bug_43_real_const_long_double_suffix.c"),
        ],
        cwd=ea_dir,
        timeout=60,
    )
    ok_c, _, _, rc_ec, _ = eacsl_exec(
        ea_dir / "ctrl_43_real_const_decimal.c", "c43_dec"
    )
    record(
        "43",
        ok_e1
        and rc_e1 == 0
        and not to_e2
        and not has_internal_crash(rc_e2, out_e2)
        and "suffixed floating-point constant that is not a double" in out_e2
        and ok_c
        and rc_ec == 0,
        f"e1={ok_e1}/{rc_e1} e2_hit={'suffixed floating-point' in out_e2} c={ok_c}/{rc_ec}",
    )

    ok_d1, _, out_d1, rc_d1, _ = eacsl_exec(
        ea_dir / "bug_52_rational_cast_double_rounding.c", "b52_dr"
    )
    ok_d2, _, _, rc_d2, _ = eacsl_exec(
        ea_dir / "bug_52_rational_cast_truncation.c", "b52_tr"
    )
    ok_c, _, _, rc_dc, _ = eacsl_exec(
        ea_dir / "ctrl_52_rational_cast_exact.c", "c52_ex"
    )
    record(
        "52",
        ok_d1
        and rc_d1 == 0
        and "double rounding might cause unsoundness" not in out_d1
        and ok_d2
        and rc_d2 == 0
        and ok_c
        and rc_dc == 0,
        f"d1={ok_d1}/{rc_d1} d2={ok_d2}/{rc_d2} c={ok_c}/{rc_dc}",
    )

    # --- share/libc (7 pairs: #44, #72, #93, #96, #97, #101, #102) ---
    lc_dir = v18_root / "libc"

    ok_b, _, _, val_b, _ = wp_check(lc_dir / "bug_44_strlcat.c", wp5)
    ok_c_wp, _, _, val_c_wp, _ = wp_check(lc_dir / "ctl_44_strlcat.c", wp5)
    ok_c_eva, rc_c_eva, _, val_c_eva, inv_c_eva = eva_check(lc_dir / "ctl_44_strlcat.c")
    record(
        "44",
        ok_b
        and not has_valid(val_b, "post_state_length")
        and ok_c_wp
        and has_valid(val_c_wp, "pre_state_length")
        and ok_c_eva
        and rc_c_eva == 0
        and not inv_c_eva
        and any("appended" in v for v in val_c_eva),
        f"b_ok={ok_b} c_wp={ok_c_wp} c_eva={ok_c_eva}",
    )

    ok_b, _, _, val_b, _ = wp_check(lc_dir / "bug_72_pclose.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(lc_dir / "ctl_72_pclose.c", wp5)
    record(
        "72",
        ok_b
        and not has_valid(val_b, "unreachable_false")
        and ok_c
        and not unk_c
        and has_valid(val_c, "open_pipe"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(lc_dir / "bug_93_realpath.c", wp5)
    ok_c, _, _, val_c, unk_c = wp_check(lc_dir / "ctl_93_realpath.c", wp5)
    record(
        "93",
        ok_b
        and not any(
            has_valid(val_b, t)
            for t in ("unreachable_buf", "unreachable_nomem", "unreachable_main")
        )
        and ok_c
        and not unk_c
        and has_valid(val_c, "null_res")
        and has_valid(val_c, "einval_set"),
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, rc_b, out_b, val_b, inv_b = eva_check(lc_dir / "bug_96_freopen.c")
    ok_c, rc_c, out_c, _, inv_c = eva_check(lc_dir / "ctl_96_freopen.c")
    record(
        "96",
        ok_b
        and rc_b == 0
        and "garbled mix" not in out_b.lower()
        and not inv_b
        and any("eq_stdin" in v for v in val_b)
        and any("branch_reached" in v for v in val_b)
        and ok_c
        and rc_c == 0
        and "garbled mix" not in out_c.lower()
        and not inv_c,
        f"b_ok={ok_b} rc_b={rc_b} c_ok={ok_c} rc_c={rc_c}",
    )

    ok_b, rc_b, _, val_b, inv_b = eva_check(lc_dir / "bug_97_iconv.c")
    ok_c, rc_c, _, val_c, unk_c = wp_check(lc_dir / "ctl_97_iconv.c", wp5)
    record(
        "97",
        ok_b
        and rc_b == 0
        and not inv_b
        and len(val_b) >= 16
        and ok_c
        and rc_c == 0
        and not unk_c
        and has_valid(val_c, "Post-condition"),
        f"b_ok={ok_b} rc_b={rc_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(lc_dir / "bug_101_format_length.c", wp5)
    ok_c, rc_c, _, _, unk_c = wp_check(
        lc_dir / "ctl_101_format_length.c", ("-wp-fct", "snprintf_safe", *wp5)
    )
    record(
        "101",
        ok_b and not has_valid(val_b, "unchanged") and ok_c and rc_c == 0 and not unk_c,
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    ok_b, _, _, val_b, _ = wp_check(lc_dir / "bug_102_wformat_length.c", wp5)
    ok_c, rc_c, _, _, unk_c = wp_check(
        lc_dir / "ctl_102_wformat_length.c", ("-wp-fct", "swprintf_safe", *wp5)
    )
    record(
        "102",
        ok_b
        and not has_valid(val_b, "fmt_unchanged")
        and ok_c
        and rc_c == 0
        and not unk_c,
        f"b_ok={ok_b} c_ok={ok_c} unk_c={unk_c}",
    )

    return {
        "passed": pairs_passed == pairs_total and len(failures) == 0,
        "pairs_passed": pairs_passed,
        "pairs_total": pairs_total,
        "failures": failures,
    }


# ---------------------------------------------------------------------------
# 6p. Genuine C99 Class A workloads (Eva, Mthread, Taint, Bitwise, Traces,
#     WP/Qed, Printer, E-ACSL, From/PDG/Slicing/Instantiate/Nonterm/SCF)
# ---------------------------------------------------------------------------


def check_class_a_workloads() -> dict[str, Any]:
    """Run genuine C99 analysis workloads under verified/tests/class_a_workloads/
    using stock Frama-C CLI flags (no -load-module / -load-script) to exercise
    already-wired verified cores across Eva domains, mthread, secure-flow,
    native bitwise, traces, WP/Qed, CIL printer, E-ACSL, and slicing/plugins."""
    wdir = TESTS_ROOT / "class_a_workloads"
    specs: list[dict[str, Any]] = [
        {
            "id": "narrow_and_dump",
            "file": "verified_domains_narrow_and_dump.c",
            "args": [
                "-eva",
                "-eva-domains",
                FULL_VERIFIED_DOMAINS,
                "-eva-msg-key",
                "d-verified-sign,d-verified-equality,d-verified-symbolic-locs,d-verified-taint,d-verified-octagon,d-verified-gauges,d-verified-bitwise,d-verified-multidim",
                "-eva-warn-key",
                "assigns:missing=inactive",
                "-eva-slevel",
                "4",
            ],
            "require_substrings": [
                "# verified-sign:",
                "# verified-symbolic-locs:",
                "# verified-taint:",
                "==END OF DUMP==",
            ],
        },
        {
            "id": "taint_secure_flow",
            "file": "verified_taint_secure_flow.c",
            "args": [
                "-eva",
                "-eva-secure-flow",
                "-eva-domains",
                "cvalue,verified-taint",
                "-eva-msg-key",
                "d-verified-taint",
                "-eva-warn-key",
                "experimental=inactive",
            ],
            "require_substrings": [
                "direct non-interference violation",
                "non-interference violation on condition",
                "indirect non-interference violation",
                "==END OF DUMP==",
            ],
        },
        {
            "id": "mthread_overwrite_bitwise",
            "file": "mthread_overwrite_and_bitwise.c",
            "args": [
                "-eva",
                "-mthread",
                "-mt-interrupt-handlers",
                "isr_handler",
                "-eva-domains",
                "cvalue,inout,verified-sign,verified-symbolic-locs,verified-gauges,verified-bitwise",
                "-eva-warn-key",
                "experimental=inactive",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "bitwise_shift_and_cvalue_bwd",
            "file": "bitwise_signed_shift_and_cvalue_bwd.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,bitwise",
                "-absolute-valid-range",
                "0-0x1000",
                "-eva-subdivide-non-linear",
                "4",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "verified_bitwise_equality_hash",
            "file": "bitwise_signed_shift_and_cvalue_bwd.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,equality,verified-bitwise",
                "-absolute-valid-range",
                "0-0x1000",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "traces_open_loop",
            "file": "traces_open_loop.c",
            "args": [
                "-eva",
                "-eva-domains",
                "traces",
                "-eva-traces-project",
                "-eva-msg-key",
                "d-traces",
                "-eva-slevel",
                "4",
            ],
            "require_substrings": ["Trace domains:"],
        },
        {
            "id": "wp_qed_float_addr_arr",
            "file": "wp_qed_float_addr_arr.c",
            "args": [
                "-wp",
                "-wp-model",
                "Typed+cast",
                "-wp-init-const",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_qed_float_ieee",
            "file": "wp_qed_float_addr_arr.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-model",
                "+float",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "acsl_hex_pdg_contracts",
            "file": "acsl_hex_scope_pdg_contracts.c",
            "args": [
                "-eva",
                "-deps",
                "-pdg",
                "-sparecode-analysis",
            ],
            "require_substrings": [],
        },
        {
            "id": "acsl_hex_slice_contract",
            "file": "acsl_hex_scope_pdg_contracts.c",
            "args": [
                "-eva",
                "-slice-assert",
                "accumulate_contract",
                "-slice-calls",
                "accumulate_contract",
            ],
            "require_substrings": [],
        },
        {
            "id": "scope_redundant_alarms",
            "file": "acsl_hex_scope_pdg_contracts.c",
            "args": [
                "-eva",
                "-eva-remove-redundant-alarms",
            ],
            "require_substrings": [],
        },
        {
            "id": "printer_attrparam",
            "file": "printer_attrparam.c",
            "args": ["-print"],
            "require_substrings": ["pair(1, 2)", "triple(10, 20, 30)"],
        },
        {
            "id": "eacsl_contracts_gmp_float",
            "file": "eacsl_contracts_gmp_float.c",
            "args": [
                "-e-acsl",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "from_pdg_slicing",
            "file": "plugins_from_pdg_slicing_inst.c",
            "args": [
                "-eva",
                "-deps",
                "-pdg",
                "-slice-return",
                "main",
            ],
            "require_substrings": [],
        },
        {
            "id": "instantiate_nonterm_scf",
            "file": "plugins_from_pdg_slicing_inst.c",
            "args": [
                "-instantiate",
                "-eva",
                "-eva-unroll-recursive-calls",
                "5",
                "-nonterm",
                "-scf",
            ],
            "require_substrings": ["constant propagation done"],
        },
        {
            "id": "gauges_narrow_and_top_loops",
            "file": "gauges_narrow_and_top_loops.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,verified-gauges",
                "-eva-warn-key",
                "assigns:missing=warning",
                "-eva-msg-key",
                "d-verified-gauges",
            ],
            "require_substrings": [],
        },
        {
            "id": "bitwise_multidim_symlocs_hash",
            "file": "bitwise_mthread_and_multidim_hash.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,symbolic-locations,multidim,verified-bitwise",
                "-eva-warn-key",
                "experimental=inactive",
            ],
            "require_substrings": [],
        },
        {
            "id": "mthread_native_bitwise_add_base",
            "file": "bitwise_mthread_and_multidim_hash.c",
            "args": [
                "-eva",
                "-mthread",
                "-mt-interrupt-handlers",
                "isr_pack",
                "-eva-domains",
                "cvalue,bitwise",
                "-eva-warn-key",
                "experimental=inactive",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "cvalue_bwd_and_float_ptr",
            "file": "cvalue_bwd_and_float_ptr.c",
            "args": [
                "-eva",
                "-absolute-valid-range",
                "0-0x1000",
                "-eva-subdivide-non-linear",
                "8",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "wp_qed_f32_bool_float",
            "file": "wp_qed_f32_bool_and_init.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-model",
                "+float",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_qed_arr_init_var",
            "file": "wp_qed_f32_bool_and_init.c",
            "args": [
                "-wp",
                "-wp-model",
                "Typed+var",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "eacsl_v20_temporal",
            "file": "eacsl_v20_full_coverage.c",
            "args": [
                "-e-acsl",
                "-e-acsl-temporal-validity",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "eacsl_v20_gmp_only",
            "file": "eacsl_v20_full_coverage.c",
            "args": [
                "-e-acsl",
                "-e-acsl-O-gmp-only",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "eacsl_v20_interlang",
            "file": "eacsl_v20_full_coverage.c",
            "args": [
                "-e-acsl",
                "-e-acsl-interlang",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "wp_v20_zeroalias",
            "file": "wp_v20_core_and_models.c",
            "args": [
                "-wp",
                "-wp-model",
                "zeroalias",
                "-wp-fct",
                "za_step",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_core_literals_filter",
            "file": "wp_v20_core_and_models.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-model",
                "Typed+ref",
                "-wp-literals",
                "-wp-filter",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_cache_replay",
            "file": "wp_v20_core_and_models.c",
            "args": [
                "-wp",
                "-wp-fct",
                "cache_alt_ergo_goal",
                "-wp-prover",
                "alt-ergo",
                "-wp-timeout",
                "5",
            ],
            "wp_cache_replay": True,
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_eva_memval",
            "file": "wp_v20_eva_and_region.c",
            "args": [],
            "post_args": [
                "-eva",
                "-then",
                "-wp",
                "-wp-model",
                "+eva",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_region_included",
            "file": "wp_v20_eva_and_region.c",
            "args": [
                "-wp",
                "-wp-model",
                "Typed+region",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_auto_tactics",
            "file": "wp_v20_auto_tactics.c",
            "args": [
                "-wp",
                "-wp-auto",
                "wp:bittestrange,wp:bitwised,wp:replace,wp:bitshift,wp:range",
                "-wp-auto-depth",
                "2",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "wp_v20_session_script",
            "file": "wp_v20_session_script.c",
            "args": [
                "-wp",
                "-wp-prover",
                "script,qed",
                "-wp-session",
                "wp_v20_session_script.session",
                "-wp-cache",
                "none",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "eva_engine_v20_subdiv",
            "file": "eva_engine_v20_subdiv_modes.c",
            "args": [
                "-eva",
                "-eva-subdivide-non-linear",
                "8",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "eva_engine_v20_prec3",
            "file": "eva_engine_v20_subdiv_modes.c",
            "args": [
                "-eva",
                "-eva-precision",
                "3",
                "-eva-slevel",
                "10",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "eva_engine_v20_prec2",
            "file": "eva_engine_v20_subdiv_modes.c",
            "args": [
                "-eva",
                "-eva-precision",
                "2",
                "-eva-widening-delay",
                "4",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "eva_engine_v20_domain_modes",
            "file": "eva_engine_v20_subdiv_modes.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,sign,equality",
                "-eva-domains-function",
                "equality:helper+rwR,equality:helper+rw,equality:main-,equality:sw_test",
                "-warn-special-float",
                "none",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_mthread_diff_if_one",
            "file": "mthread_diff_if_one_v21.c",
            "args": [
                "-eva",
                "-mthread",
                "-mt-threads-lib",
                "pthreads",
                "-eva-warn-key",
                "experimental=inactive",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_cvalue_bwd_float_arith",
            "file": "cvalue_bwd_float_arith_v21.c",
            "args": [
                "-eva",
                "-eva-slevel",
                "4",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_offsm_top_kill",
            "file": "offsm_top_kill_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,bitwise",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_multidim_copy_erase",
            "file": "multidim_copy_erase_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,verified-multidim",
                "-absolute-valid-range",
                "0x1000-0x2000",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_gauges_narrow_top",
            "file": "gauges_narrow_top_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,verified-gauges",
                "-eva-warn-key",
                "assigns:missing=warning",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_bitwise_float_cast",
            "file": "bitwise_float_cast_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue,verified-bitwise",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_domain_mode",
            "file": "domain_mode_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "cvalue",
                "-eva-domains-function",
                "equality:f+rw",
                "-kernel-msg-key",
                "cmdline",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_subdiv_nz",
            "file": "subdiv_nz_v21.c",
            "args": [
                "-eva",
                "-eva-subdivide-non-linear",
                "8",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_aorai_b3_not",
            "file": "aorai_b3_not_v21.c",
            "args": [
                "-aorai-automata",
                "aorai_b3_not_v21.ya",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_aorai_included_range",
            "file": "aorai_included_range_v21.c",
            "args": [
                "-aorai-automata",
                "aorai_included_range_v21.ya",
                "-machdep",
                "x86_64",
            ],
            "post_args": [
                "-then-on",
                "aorai",
                "-print",
            ],
            "require_substrings": ["1 <= aorai_counter"],
        },
        {
            "id": "v21_eva_causal_mix_noconstfold",
            "file": "eva_causal_mix_v21.c",
            "args": [
                "-no-constfold",
                "-warn-invalid-pointer",
                "-eva",
                "-eva-domains",
                "cvalue,equality",
                "-eva-slevel",
                "16",
                "-lib-entry",
                "-main",
                "entry_eva_mix",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_eva_causal_mix_constfold_report",
            "file": "eva_causal_mix_v21.c",
            "args": [
                "-constfold",
                "-eva",
                "-machdep",
                "x86_64",
            ],
            "post_args": [
                "-then",
                "-report",
                "-then",
                "-report-unclassified-warning",
                "ERROR",
                "-report-unclassified-untried",
                "REVIEW",
                "-report-classify",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_eva_causal_mix_slice_loop",
            "file": "eva_causal_mix_v21.c",
            "args": [
                "-eva",
                "-slice-loop-inv",
                "entry_eva_mix",
                "-machdep",
                "x86_64",
            ],
            "post_args": [
                "-then-on",
                "Slicing export",
                "-print",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_eva_causal_mix_numerors",
            "file": "eva_causal_mix_v21.c",
            "args": [
                "-eva",
                "-eva-domains",
                "numerors",
                "-eva-msg-key=d-numerors",
                "-eva-warn-key",
                "experimental=inactive",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_variadic_wchar",
            "file": "variadic_wchar_v21.c",
            "args": [
                "-eva",
                "-print",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["printf_va_"],
        },
        {
            "id": "v21_variadic_funptr_reject",
            "file": "variadic_funptr_reject_v21.c",
            "args": [
                "-machdep",
                "x86_64",
            ],
            "expect_exit": 3,
            "require_substrings": ["doesn't handle calls to a pointer to the variadic builtin"],
        },
        {
            "id": "v21_wp_region_alias_cast",
            "file": "wp_region_alias_v21.c",
            "args": [
                "-wp",
                "-wp-model",
                "Typed+cast",
                "-wp-fct",
                "f_void_fun,f_layout_cast,f_frame_test",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_bitrange",
            "file": "wp_bitrange_v21.c",
            "args": [
                "-wp",
                "-wp-prover",
                "script,qed",
                "-wp-session",
                "wp_bitrange_v21.session",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_region_node",
            "file": "wp_region_alias_v21.c",
            "args": [
                "-wp",
                "-wp-model",
                "Typed+region",
                "-wp-fct",
                "f_region_test",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_alias_summary_mem",
            "file": "wp_region_alias_v21.c",
            "args": [
                "-alias",
                "-alias-verbose",
                "3",
                "-no-variadic-translation",
                "-main",
                "main_alias",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [],
        },
        {
            "id": "v21_wp_compute_ite",
            "file": "wp_compute_ite_v21.c",
            "args": [
                "-wp",
                "-wp-prover",
                "script,qed",
                "-wp-session",
                "wp_compute_ite_v21.session",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_bittest",
            "file": "wp_bittest_v21.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-auto",
                "wp:bittestrange",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_f32_round",
            "file": "wp_f32_round_v21.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-model",
                "+float",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_consequence",
            "file": "wp_consequence_v21.c",
            "args": [
                "-wp",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_acst_aset",
            "file": "wp_acst_aset_v21.c",
            "args": [
                "-wp",
                "-wp-model",
                "+zeroalias",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v21_wp_bittest_lsr",
            "file": "wp_bittest_lsr_v21.c",
            "args": [
                "-no-constfold",
                "-wp",
                "-wp-prover",
                "qed",
                "-wp-cache",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:"],
        },
        {
            "id": "v22_wp_memvar_range_check_2d",
            "file": "wp_memvar_range_check_2d_v22.c",
            "args": [
                "-wp",
                "-wp-prover",
                "none",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "Goal typed_valid_row_slice_ensures : trivial",
                "Goal typed_oob_row_slice_ensures : not tried",
            ],
        },
        {
            "id": "v22_offsm_bw_store",
            "file": "offsm_bw_store_v22.c",
            "args": [
                "-machdep",
                "gcc_x86_64",
                "-eva",
                "-eva-domains",
                "cvalue,bitwise",
                "-eva-msg-key",
                "d-bitwise",
            ],
            "require_substrings": [
                "mid_byte IN {0}",
                "0 alarms generated by the analysis.",
            ],
        },
        {
            "id": "v22_gauges_top_preserve_loops",
            "file": "gauges_top_preserve_loops_v22.c",
            "args": [
                "-eva",
                "-eva-domains=-cvalue,verified-gauges",
                "-eva-domains-function",
                "verified-gauges:write_top_ro+r",
                "-eva-msg-key",
                "d-verified-gauges",
            ],
            "require_substrings": [
                "2 functions analyzed (out of 2): 100% coverage.",
                "17 statements reached (out of 17): 100% coverage.",
            ],
        },
        {
            "id": "v22_mthread_bitwise_hash",
            "file": "mthread_bitwise_hash_v22.c",
            "args": [
                "-mthread",
                "-mt-threads-lib",
                "pthreads",
                "-eva-domains",
                "cvalue,verified-bitwise",
                "-eva-slevel",
                "8",
                "-eva",
                "-eva-warn-key",
                "experimental=inactive",
            ],
            "require_substrings": [
                "3 functions analyzed (out of 3): 100% coverage.",
                "0 alarms generated by the analysis.",
            ],
        },
        {
            "id": "v22_cil_types_layout_x86_64",
            "file": "cil_types_layout_v22.c",
            "args": [
                "-machdep",
                "gcc_x86_64",
                "-constfold",
                "-eva",
            ],
            "require_substrings": [
                "sz_up IN {9}",
                "sz_ur IN {10}",
                "al_ur IN {2}",
                "Assertions        5 valid     0 unknown     0 invalid      5 total",
                "100% of the logical properties reached have been proven.",
            ],
        },
        {
            "id": "v22_cil_types_layout_x86_32",
            "file": "cil_types_layout_v22.c",
            "args": [
                "-machdep",
                "gcc_x86_32",
                "-eva",
            ],
            "require_substrings": [
                "sz_up IN {9}",
                "sz_ur IN {10}",
                "al_ur IN {2}",
                "Assertions        5 valid     0 unknown     0 invalid      5 total",
                "100% of the logical properties reached have been proven.",
            ],
        },
        {
            "id": "v22_cil_types_layout_x86_16",
            "file": "cil_types_layout_v22.c",
            "args": [
                "-machdep",
                "x86_16",
                "-eva",
            ],
            "require_substrings": [
                "sz_up IN {9}",
                "sz_ur IN {10}",
                "al_ur IN {2}",
                "Assertions        5 valid     0 unknown     0 invalid      5 total",
                "100% of the logical properties reached have been proven.",
            ],
        },
        {
            "id": "v22_builtins_float_math",
            "file": "builtins_float_math_v22.c",
            "args": [
                "-eva",
                "-eva-builtins-auto",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "3 functions analyzed (out of 3): 100% coverage.",
                "Preconditions    17 valid     1 unknown     0 invalid     18 total",
            ],
        },
        {
            "id": "v22_eacsl_interval_float",
            "file": "eacsl_interval_float_v22.c",
            "args": [
                "-e-acsl",
                "-machdep",
                "x86_64",
            ],
            "post_args": [
                "-then-on",
                "e-acsl",
                "-print",
            ],
            "require_substrings": [
                'translation done in project "e-acsl".',
                "__e_acsl_assert(",
            ],
        },
        {
            "id": "v22_eva_abs_align",
            "file": "eva_abs_align_v22.c",
            "args": [
                "-eva",
                "-eva-warn-copy-indeterminate=-@all",
                "-warn-unaligned-pointer",
                "-absolute-valid-range",
                "0x1000-0x2000",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "Assertions        2 valid     0 unknown     0 invalid      2 total",
                "100% of the logical properties reached have been proven.",
            ],
        },
        {
            "id": "v22_subdiv_non_linear",
            "file": "subdiv_non_linear_v22.c",
            "args": [
                "-eva",
                "-eva-subdivide-non-linear",
                "16",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "Assertions        1 valid     0 unknown     0 invalid      1 total",
                "100% of the logical properties reached have been proven.",
            ],
        },
        {
            "id": "v22_wp_gap_cmath_vset_tac",
            "file": "wp_gap_cmath_vset_tac_v22.c",
            "args": [
                "-wp",
                "-wp-prover",
                "qed",
                "-wp-print",
                "-wp-auto",
                "wp:bitwised,wp:range",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:   22 / 24"],
        },
        {
            "id": "v22_wp_gap_caveat_tu_addrof",
            "file": "wp_gap_cmath_vset_tac_v22.c",
            "args": [
                "-wp",
                "-wp-model",
                "Caveat",
                "-wp-prover",
                "qed",
                "-wp-fct",
                "test_caveat_glob",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": ["Proved goals:    4 / 4"],
        },
        {
            "id": "v23_ptr_narrow",
            "file": "ptr_narrow_v23.c",
            "args": [
                "-eva",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "0 alarms generated by the analysis.",
            ],
        },
        {
            "id": "v23_eq_mod_inc",
            "file": "eq_mod_inc_v23.c",
            "args": [
                "-eva",
                "-eva-domains",
                "verified-equality",
                "-eva-slevel",
                "0",
                "-eva-widening-delay",
                "1",
                "-machdep",
                "x86_64",
            ],
            "require_substrings": [
                "0 alarms generated by the analysis.",
            ],
        },
    ]

    cases: list[dict[str, Any]] = []
    failures: list[dict[str, Any]] = []
    crashes = 0
    passed_count = 0

    for spec in specs:
        cfile = wdir / spec["file"]
        if not cfile.is_file():
            row = {
                "id": spec["id"],
                "file": spec["file"],
                "passed": False,
                "exit": -1,
                "crash": False,
                "timeout": False,
                "timeout_limit_s": 60,
                "detail": f"missing fixture {spec['file']}",
            }
            cases.append(row)
            failures.append(row)
            continue

        if spec.get("wp_cache_replay"):
            with tempfile.TemporaryDirectory() as cache_dir:
                cmd1 = [
                    "frama-c",
                    "-no-unicode",
                    *spec["args"],
                    "-wp-cache",
                    "update",
                    "-wp-cache-dir",
                    cache_dir,
                    str(cfile),
                ]
                code1, out1, timed_out1 = run_cmd(cmd1, cwd=wdir, timeout=60)
                if code1 == 0 and not has_crash(code1, out1) and not timed_out1:
                    cmd2 = [
                        "frama-c",
                        "-no-unicode",
                        *spec["args"],
                        "-wp-cache",
                        "replay",
                        "-wp-cache-dir",
                        cache_dir,
                        str(cfile),
                    ]
                    code, out, timed_out = run_cmd(cmd2, cwd=wdir, timeout=60)
                else:
                    code, out, timed_out = code1, out1, timed_out1
        else:
            post_args = spec.get("post_args", [])
            cmd = [
                "frama-c",
                "-no-unicode",
                *spec["args"],
                str(cfile),
                *post_args,
            ]
            code, out, timed_out = run_cmd(cmd, cwd=wdir, timeout=60)
        crash = has_crash(code, out)
        missing = [s for s in spec["require_substrings"] if s not in out]
        expect_exit = spec.get("expect_exit", 0)
        ok = (code == expect_exit) and (not crash) and (not timed_out) and (not missing)
        if crash:
            crashes += 1
        if ok:
            passed_count += 1
        detail = ""
        if not ok:
            parts = [f"exit={code}"]
            if crash:
                parts.append("crash=true")
            if timed_out:
                parts.append("timeout=true")
            if missing:
                parts.append(f"missing={missing}")
            detail = " ".join(parts)
        row = {
            "id": spec["id"],
            "file": spec["file"],
            "passed": ok,
            "exit": code,
            "crash": crash,
            "timeout": timed_out,
            "timeout_limit_s": 60,
            "detail": detail,
        }
        cases.append(row)
        if not ok:
            failures.append(row)

    return {
        "passed": passed_count == len(specs) and crashes == 0,
        "cases_passed": passed_count,
        "cases_total": len(specs),
        "crashes": crashes,
        "failures": failures,
        "cases": cases,
    }


# ---------------------------------------------------------------------------
# 7. Upstream ptests across the verified subsystem suites
# ---------------------------------------------------------------------------


def check_ptests(jobs: int) -> dict[str, Any]:
    """Run the upstream ptests suites and sort every result that differs from its oracle into
    three buckets, by its entry in verified/tests/ptests_classification.json:
      - attributed: category "soundness_fix" or "precision";
      - known unattributed: category "unattributed", a case whose entry in a generated
        classification file of Frama-C-Verification has attribution "none" (disclosed in its
        docs/TEST_ORACLE_ATTRIBUTION.md). Reported, never a failure;
      - unexpected: no entry. Any unexpected result fails the check.
    """
    cls_path = TESTS_ROOT / "ptests_classification.json"
    classification = json.loads(cls_path.read_text(encoding="utf-8"))

    start = time.perf_counter()
    code, out, _ = run_cmd(
        ["bash", "./dev/test.sh", "-p", *PTESTS_SUITES, "--", "-j", str(jobs)],
        cwd=FORK_ROOT,
        timeout=900,
    )
    elapsed = round(time.perf_counter() - start, 2)

    # Compare every generated result log against its upstream oracle across the 11 suites.
    total_cases = 0
    identical_cases = 0
    classified_soundness: list[str] = []
    classified_precision: list[str] = []
    known_unattributed: list[str] = []
    unexpected_diffs: list[str] = []
    per_suite: dict[str, dict[str, int]] = {}

    for suite in PTESTS_SUITES:
        suite_dir = FORK_ROOT / suite
        build_suite = FORK_ROOT / "_build" / "default" / suite
        case_keys: set[str] = set()
        diff_keys: set[str] = set()

        for res_dir in sorted(build_suite.glob("result*")):
            if not res_dir.is_dir():
                continue
            suffix = res_dir.name[len("result") :]
            oracle_dir = suite_dir / f"oracle{suffix}"
            for log_file in sorted(res_dir.iterdir()):
                if not log_file.is_file():
                    continue
                if log_file.name.endswith(".res.log"):
                    stem = log_file.name[: -len(".res.log")]
                    oracle_file = oracle_dir / f"{stem}.res.oracle"
                    if (
                        not oracle_file.exists()
                        and (oracle_dir / log_file.name).exists()
                    ):
                        oracle_file = oracle_dir / log_file.name
                elif log_file.name.endswith(".err.log"):
                    stem = log_file.name[: -len(".err.log")]
                    oracle_file = oracle_dir / f"{stem}.err.oracle"
                    if (
                        not oracle_file.exists()
                        and (oracle_dir / log_file.name).exists()
                    ):
                        oracle_file = oracle_dir / log_file.name
                else:
                    continue
                key = (
                    f"{suite}/{stem}"
                    if not suffix
                    else f"{suite}/{suffix.lstrip('_')}/{stem}"
                )
                # Normalize default oracle directory keys to "<suite>/<stem>"
                if not suffix:
                    key = f"{suite}/{stem}"
                case_keys.add(key)
                actual_bytes = log_file.read_bytes().replace(b"\r\n", b"\n")
                expected_bytes = (
                    oracle_file.read_bytes().replace(b"\r\n", b"\n")
                    if oracle_file.exists()
                    else b""
                )
                if actual_bytes != expected_bytes:
                    diff_keys.add(key)

        s_tot = len(case_keys)
        s_diff = len(diff_keys)
        s_id = s_tot - s_diff
        s_snd = 0
        s_prec = 0
        s_unattr = 0
        s_unexp = 0
        for k in sorted(diff_keys):
            entry = classification.get(k)
            if entry is None:
                unexpected_diffs.append(k)
                s_unexp += 1
            elif entry.get("category") == "unattributed":
                known_unattributed.append(k)
                s_unattr += 1
            elif entry.get("category") == "soundness_fix":
                classified_soundness.append(k)
                s_snd += 1
            else:
                classified_precision.append(k)
                s_prec += 1

        total_cases += s_tot
        identical_cases += s_id
        per_suite[suite] = {
            "total": s_tot,
            "identical": s_id,
            "soundness_fix": s_snd,
            "precision": s_prec,
            "known_unattributed": s_unattr,
            "unexpected": s_unexp,
        }

    return {
        "passed": (total_cases > 0) and (len(unexpected_diffs) == 0),
        "dune_exit": code,
        "seconds": elapsed,
        "total_cases": total_cases,
        "identical_cases": identical_cases,
        "classified_soundness_fixes": len(classified_soundness),
        "classified_precision_diffs": len(classified_precision),
        "known_unattributed_diffs": [
            {
                "case": k,
                "layer": classification[k].get("layer", ""),
                "issues": classification[k].get("issues", []),
                "reason": classification[k].get("reason", ""),
            }
            for k in known_unattributed
        ],
        "unexpected_diffs": unexpected_diffs,
        "per_suite": per_suite,
        "dune_output_tail": out.splitlines()[-20:] if total_cases == 0 else [],
    }


# Report keys whose value is a list of failed case rows.
MANIFEST_AUDIT_TIMEOUT_S = 900


def run_manifest_audit(
    merge_json: Path | None, verification_repo: Path | None
) -> dict[str, Any]:
    """Run audit_manifest.py and keep every error it reports, not only the last line.

    The audit writes its result to a JSON file. When it writes none (it timed
    out or stopped early), the error lines are read from its output instead.
    """
    cmd = [
        sys.executable,
        str(FORK_ROOT / "verified" / "scripts" / "audit_manifest.py"),
    ]
    if merge_json is not None and verification_repo is not None:
        cmd += [
            "--reassess-merge-json",
            str(merge_json.resolve()),
            "--verification-repo",
            str(verification_repo.resolve()),
        ]
    with tempfile.TemporaryDirectory(prefix="audit-manifest-") as tmp:
        out_json = Path(tmp) / "audit.json"
        rc, out, timed_out = run_cmd(
            [*cmd, "--json-out", str(out_json)],
            cwd=FORK_ROOT,
            timeout=MANIFEST_AUDIT_TIMEOUT_S,
        )
        data = (
            json.loads(out_json.read_text(encoding="utf-8"))
            if out_json.is_file()
            else None
        )
    lines = [ln for ln in out.strip().splitlines() if ln.strip()]
    res: dict[str, Any] = {
        "passed": rc == 0,
        "summary": lines[-1] if lines else "",
        "errors": [],
        "rebase_needed": [],
        "upstream_target": None,
        "touched_patched_files": [],
        "timeout": timed_out,
        "timeout_limit_s": MANIFEST_AUDIT_TIMEOUT_S,
    }
    if data is not None:
        res["passed"] = rc == 0 and bool(data["passed"])
        res["summary"] = data["summary"]
        res["errors"] = list(data["errors"])
        res["rebase_needed"] = list(data["rebase_needed"])
        res["upstream_target"] = data.get("upstream_target")
        res["touched_patched_files"] = list(data.get("touched_patched_files", []))
    elif rc != 0:
        listed = [ln.strip()[2:] for ln in lines if ln.startswith("  - ")]
        res["errors"] = listed or lines[-1:]
    if timed_out:
        res["passed"] = False
        res["summary"] = (
            f"audit_manifest.py timed out after {MANIFEST_AUDIT_TIMEOUT_S} s"
        )
    return res


def render_manifest_findings(m: dict[str, Any]) -> list[str]:
    """Every error and every section to rebase the manifest audit reported."""
    errors = m.get("errors") or []
    rebase = m.get("rebase_needed") or []
    if not errors and not rebase:
        return []
    lines = ["", "### Manifest Audit Findings", ""]
    lines.extend(f"- {' '.join(str(e).split())}" for e in errors)
    if rebase:
        target = str(m.get("upstream_target") or "")[:10]
        if errors:
            lines.append("")
        lines.append(
            f"Layer patch sections to rebase onto upstream target `{target}` before the "
            "fork's upstream base advances:"
        )
        lines.append("")
        lines.extend(f"- {' '.join(str(r).split())}" for r in rebase)
    return lines


FAILURE_LIST_KEYS = ("failures", "track1_failures", "engine_failures")
MD_FAILED_CASES_MAX = 50
MD_DETAIL_MAX = 160


def _md_cell(value: Any, limit: int = MD_DETAIL_MAX) -> str:
    """One Markdown table cell: one line, no pipe or backtick, at most `limit` chars."""
    if isinstance(value, list):
        value = "; ".join(str(v) for v in value)
    flat = " ".join(str(value).split())
    if len(flat) > limit:
        flat = flat[: limit - 3] + "..."
    return flat.replace("|", "\\|").replace("`", "'")


def failed_case_rows(report: dict[str, Any]) -> list[tuple[str, dict[str, Any]]]:
    """(check, row) for every failed case row of every check of the report."""
    found: list[tuple[str, dict[str, Any]]] = []
    for check, section in report.items():
        if not isinstance(section, dict):
            continue
        for key in FAILURE_LIST_KEYS:
            label = check if key == "failures" else f"{check}.{key}"
            for row in section.get(key) or []:
                if isinstance(row, dict):
                    found.append((label, row))
    return found


def render_failed_cases(report: dict[str, Any]) -> list[str]:
    rows = failed_case_rows(report)
    if not rows:
        return []
    lines = [
        "",
        "### Failed Cases",
        "",
        "`not reported` means the harness of that check does not record the field.",
        "",
        "| Check | Case | Timed out | Time limit | Detail |",
        "| :--- | :--- | :---: | :---: | :--- |",
    ]
    for check, row in rows[:MD_FAILED_CASES_MAX]:
        scope = [str(row[k]) for k in ("subsystem", "domain", "mode") if row.get(k)]
        ident = row.get("id") or row.get("file") or row.get("name") or "?"
        case = "/".join([*scope, str(ident)])
        if "timeout" not in row:
            timed_out = "not reported"
        else:
            timed_out = "**yes**" if row["timeout"] else "no"
        limit = row.get("timeout_limit_s")
        limit_cell = "not reported" if limit is None else f"{limit} s"
        detail: Any = ""
        for key in ("detail", "observed", "failures"):
            if row.get(key) not in (None, "", []):
                detail = row[key]
                break
        lines.append(
            f"| {check} | `{_md_cell(case, 120)}` | {timed_out} | {limit_cell} "
            f"| {_md_cell(detail)} |"
        )
    if len(rows) > MD_FAILED_CASES_MAX:
        lines.append("")
        lines.append(
            f"{len(rows) - MD_FAILED_CASES_MAX} more failed cases are listed "
            "in the JSON report."
        )
    return lines


TEST_ORACLE_ATTRIBUTION_URL = "https://github.com/Harvester57/Frama-C-verification/blob/main/docs/TEST_ORACLE_ATTRIBUTION.md"


def render_known_unattributed(pt: dict[str, Any]) -> list[str]:
    """Every ptests result that differs from its oracle with no layer credited with the change."""
    rows = pt.get("known_unattributed_diffs", [])
    if not rows:
        return []
    lines = [
        "",
        "### Known Unattributed `ptests` Differences",
        "",
        (
            f"`{len(rows)}` results differ from upstream's oracle and their entry in the generated "
            "classification files of Frama-C-Verification has attribution `none`: neither a layer nor an "
            f"issue is credited with the change ([`docs/TEST_ORACLE_ATTRIBUTION.md`]({TEST_ORACLE_ATTRIBUTION_URL})). "
            "The assessment reports them and does not fail on them."
        ),
        "",
        "| Case | Changes at the Tier 1 step of | Issues |",
        "| :--- | :--- | :--- |",
    ]
    for r in rows:
        issues = ", ".join(f"#{i}" for i in r.get("issues", [])) or "-"
        lines.append(f"| `{r['case']}` | `{r.get('layer') or '-'}` | {issues} |")
    return lines


def render_markdown(report: dict[str, Any]) -> str:
    lines = [
        "## Frama-C Verified Fork Assessment",
        "",
        f"- **Frama-C version:** `{report['frama_c_version']}`",
        f"- **Fork commit:** `{report['fork_commit'][:12]}`",
        f"- **Overall status:** `{'PASS' if report['overall_passed'] else 'FAIL'}` ({report['elapsed_seconds']}s)",
    ]
    pt_head = report.get("ptests")
    if pt_head is not None and pt_head.get("known_unattributed_diffs"):
        lines.append(
            f"- **Known unattributed `ptests` differences:** "
            f"`{len(pt_head['known_unattributed_diffs'])}` (reported, not a failure; listed under "
            "Known Unattributed `ptests` Differences)"
        )
    lines += [
        "",
        "| Check | Result | Details |",
        "| :--- | :---: | :--- |",
    ]

    def row(name: str, ok: bool, detail: str) -> None:
        lines.append(f"| {name} | `{'PASS' if ok else 'FAIL'}` | {detail} |")

    m = report["manifest_audit"]
    row("Manifest & extraction hygiene", m["passed"], _md_cell(m["summary"], 600))

    b = report["builtin_domains"]
    row(
        "Built-in verified Eva domains",
        b["passed"],
        f"{len(b['found'])}/{len(EXPECTED_BUILTIN_DOMAINS)} registered without `-load-module`",
    )

    k = report["kernel"]
    row(
        "Kernel probes + Track 2 Eva",
        k["passed"],
        f"probes {k['probes_passed']}/{k['probes_total']}, Eva {k['eva_passed']}/{k['eva_total']}",
    )

    e = report["eva_domains_and_engine"]
    row(
        "Eva domains + Engine taint hooks",
        e["passed"],
        f"Track 1 {e['track1_passed']}/{e['track1_total']}, Engine {e['engine_passed']}/{e['engine_total']}",
    )

    fs = report["simultaneous_fullstack"]
    row(
        "Simultaneous 8-domain full-stack",
        fs["passed"],
        f"{fs['cases_passed']}/{fs['cases_total']} sound, {fs['crashes']} crashes",
    )

    ne = report["non_eva"]
    row(
        "Non-Eva v3 (RTE, ACSL, CIL, WP/Why3)",
        ne["passed"],
        f"{ne['cases_passed']}/{ne['cases_total']} sound",
    )

    v4 = report["v4_subsystems"]
    row(
        "v4 Subsystems (Parser, KernelSpec, WpBackend, FPS)",
        v4["passed"],
        f"{v4['cases_passed']}/{v4['cases_total']} sound, {v4['crashes']} crashes",
    )

    v5 = report["v5_subsystems"]
    row(
        "v5 Subsystems (E-ACSL, E-ACSL Ext, Specialized Plugins)",
        v5["passed"],
        f"{v5['cases_passed']}/{v5['cases_total']} sound, {v5['crashes']} crashes",
    )

    hk = report["hptmap_kernel"]
    row(
        "Kernel Hptmap_core (Hptmap/Hptset)",
        hk["passed"],
        f"defects {hk['defects_passed']}/{hk['defects_total']}, "
        f"controls {hk['controls_passed']}/{hk['controls_total']}, "
        f"stresses {hk['stresses_passed']}/{hk['stresses_total']}",
    )

    v6 = report["v6_subsystems"]
    row(
        "v6 Subsystems (KernelStdlibAux: variadic, analysis, printing, libc)",
        v6["passed"],
        f"{v6['cases_passed']}/{v6['cases_total']} sound, "
        f"roundtrips {v6['roundtrips_passed']}/{v6['roundtrips_total']}, "
        f"libc_sanity={v6['libc_sanity_passed']}, {v6['crashes']} crashes",
    )

    ee = report["eva_ext"]
    row(
        "Standalone Eva Cores (8 cores)",
        ee["passed"],
        f"defects {ee['defects_passed']}/{ee['cases_total']}, "
        f"controls {ee['controls_passed']}/{ee['cases_total']}, {ee['crashes']} crashes",
    )

    v7 = report["eva_core_v7"]
    row(
        "Drop-In v7 Final Eva Cores (8 cores)",
        v7["passed"],
        f"defects {v7['defects_passed']}/{v7['cases_total']}, "
        f"controls {v7['controls_passed']}/{v7['cases_total']}, {v7['crashes']} crashes",
    )

    v8a = report["wp_full_v8"]
    row(
        "Drop-In v8a Full WP/Qed/VC/Region/Alias (3 cores)",
        v8a["passed"],
        f"defects {v8a['defects_passed']}/{v8a['cases_total']}, "
        f"controls {v8a['controls_passed']}/{v8a['cases_total']}, {v8a['crashes']} crashes",
    )

    v8b = report["cil_acsl_full_v8"]
    row(
        "Drop-In v8b Full CIL/CilTransform/ACSL (3 cores)",
        v8b["passed"],
        f"defects {v8b['defects_passed']}/{v8b['cases_total']}, "
        f"controls {v8b['controls_passed']}/{v8b['cases_total']}, "
        f"oracle_parity={v8b['oracle_passed']}, {v8b['crashes']} crashes",
    )

    v9a = report["wp_gap_v9"]
    row(
        "Drop-In v9a Stage 49 WpGap_core (1 core)",
        v9a["passed"],
        f"defects {v9a['defects_passed']}/{v9a['cases_total']}, "
        f"controls {v9a['controls_passed']}/{v9a['cases_total']}, {v9a['crashes']} crashes",
    )

    v9b = report["eva_gap_v9"]
    row(
        "Drop-In v9b Stage 50 EvaGap_core + 24 Section 3B upgrades (1 core)",
        v9b["passed"],
        f"defects {v9b['defects_passed']}/{v9b['cases_total']}, "
        f"controls {v9b['controls_passed']}/{v9b['cases_total']}, "
        f"glue_24={v9b['glue_probe_passed']}, {v9b['crashes']} crashes",
    )

    v10 = report["eva_tail_v10"]
    row(
        "Drop-In v10 Native Eva Tail (BuiltinsFloat/Cvalue/InoutSign/BitwiseOffsm)",
        v10["passed"],
        f"defects {v10['defects_passed']}/{v10['cases_total']}, "
        f"controls {v10['controls_passed']}/{v10['cases_total']}, "
        f"smoke {v10['cli_smoke_passed']}/{v10['cli_smoke_total']}, {v10['crashes']} crashes",
    )

    v10b = report["glue_v10"]
    row(
        "Drop-In v10b Glue Upgrade (13 Non-Eva Rocq + v4/v6/Engine + #180)",
        v10b["passed"],
        f"cases {v10b['defects_passed']}/{v10b['cases_total']}, "
        f"probes {v10b['standalone_passed']}/{v10b['standalone_total']}, "
        f"smoke {v10b['cli_smoke_passed']}/{v10b['cli_smoke_total']}, {v10b['crashes']} crashes",
    )

    v11 = report["kernel_v11"]
    row(
        "Drop-In v11 Track 2 Kernel Closure (297 abstract_interp ops, #440/#442/#443/#444)",
        v11["passed"],
        f"probes {v11['probe_passed']}/{v11['probe_total']}, "
        f"C99 reproducers {v11['c_reproducers_passed']}/{v11['c_reproducers_total']}",
    )

    v18 = report["pipeline_compat_v18"]
    row(
        "Drop-In v18 Pipeline Compatibility (19 Bucket 2+3 pairs)",
        v18["passed"],
        f"pairs {v18['pairs_passed']}/{v18['pairs_total']}",
    )

    caw = report["class_a_workloads"]
    row(
        "Class A C99 Workloads (Eva, Mthread, Taint, Bitwise, Traces, WP/Qed, E-ACSL, Plugins)",
        caw["passed"],
        f"{caw['cases_passed']}/{caw['cases_total']} passed, {caw['crashes']} crashes",
    )

    pt = report.get("ptests")
    if pt is not None:
        row(
            f"Upstream ptests ({len(PTESTS_SUITES)} suites)",
            pt["passed"],
            f"{pt['identical_cases']}/{pt['total_cases']} identical, "
            f"{pt['classified_soundness_fixes']} soundness fixes, "
            f"{pt['classified_precision_diffs']} precision diffs, "
            f"{len(pt.get('known_unattributed_diffs', []))} known unattributed, "
            f"{len(pt['unexpected_diffs'])} unexpected ({pt['seconds']}s)",
        )
        if pt["unexpected_diffs"]:
            lines.append("")
            lines.append("### Unexpected `ptests` Differences")
            for u in pt["unexpected_diffs"][:30]:
                lines.append(f"- `{u}`")
        lines.extend(render_known_unattributed(pt))

    lines.extend(render_manifest_findings(report["manifest_audit"]))
    lines.extend(render_failed_cases(report))

    return "\n".join(lines) + "\n"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--ptests",
        action="store_true",
        help=f"Also run the {len(PTESTS_SUITES)} upstream verified-subsystem ptests suites.",
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=max(1, min(8, os.cpu_count() or 2)),
        help="Parallel worker count.",
    )
    parser.add_argument(
        "--json-out", type=Path, default=None, help="Path to write JSON report."
    )
    parser.add_argument(
        "--md-out", type=Path, default=None, help="Path to write Markdown summary."
    )
    parser.add_argument(
        "--reassess-merge-json",
        type=Path,
        default=None,
        help=(
            "Upstream re-assessment only: reassess_upstream.py prepare output, passed "
            "to audit_manifest.py so that patched files upstream changed are compared "
            "with the upstream target plus the layer patches."
        ),
    )
    parser.add_argument(
        "--verification-repo",
        type=Path,
        default=None,
        help=(
            "Upstream re-assessment only: a Frama-C-Verification git repository holding "
            "the manifest's source_commit (with --reassess-merge-json)."
        ),
    )
    args = parser.parse_args()
    if (args.reassess_merge_json is None) != (args.verification_repo is None):
        parser.error("--reassess-merge-json and --verification-repo go together")

    t0 = time.perf_counter()

    # Metadata
    rc_ver, ver_out, _ = run_cmd(["frama-c", "-version"], cwd=FORK_ROOT)
    rc_sha, sha_out, _ = run_cmd(["git", "rev-parse", "HEAD"], cwd=FORK_ROOT)
    frama_c_version = (
        ver_out.strip().splitlines()[0]
        if rc_ver == 0 and ver_out.strip()
        else "unknown"
    )
    fork_commit = sha_out.strip() if rc_sha == 0 and sha_out.strip() else "uncommitted"

    # 1. Manifest & hygiene audit
    manifest_res = run_manifest_audit(args.reassess_merge_json, args.verification_repo)
    print(
        f"[assess] manifest: {'PASS' if manifest_res['passed'] else 'FAIL'} - {manifest_res['summary']}",
        flush=True,
    )
    for line in manifest_res["errors"]:
        print(f"[assess] manifest error: {line}", flush=True)
    for line in manifest_res["rebase_needed"]:
        print(f"[assess] manifest rebase needed: {line}", flush=True)

    # 2. Built-in verified Eva domains
    builtin_res = check_builtin_domains()
    print(
        f"[assess] builtin domains: {'PASS' if builtin_res['passed'] else 'FAIL'} ({len(builtin_res['found'])}/8)",
        flush=True,
    )

    # 3. Kernel probes + Track 2 Eva
    kernel_res = check_kernel()
    print(
        f"[assess] kernel: {'PASS' if kernel_res['passed'] else 'FAIL'} "
        f"(probes {kernel_res['probes_passed']}/{kernel_res['probes_total']}, "
        f"eva {kernel_res['eva_passed']}/{kernel_res['eva_total']})",
        flush=True,
    )

    # 4. Eva domains + Engine taint hooks
    eva_res = check_eva_domains_and_engine(args.jobs)
    print(
        f"[assess] eva+engine: {'PASS' if eva_res['passed'] else 'FAIL'} "
        f"(track1 {eva_res['track1_passed']}/{eva_res['track1_total']}, "
        f"engine {eva_res['engine_passed']}/{eva_res['engine_total']})",
        flush=True,
    )

    # 5. Cross-layer simultaneous 8-domain full-stack
    fullstack_res = check_simultaneous_fullstack(args.jobs)
    print(
        f"[assess] fullstack 8-domain: {'PASS' if fullstack_res['passed'] else 'FAIL'} "
        f"({fullstack_res['cases_passed']}/{fullstack_res['cases_total']}, crashes={fullstack_res['crashes']})",
        flush=True,
    )

    # 6..6p. Run Non-Eva v3, v4, v5, hptmap_kernel, v6, eva_ext, eva_core_v7, v8a, v8b, v9a, v9b, v10, v10b, v11, v18, and class_a_workloads checkers concurrently
    # Respect --jobs so 4-vCPU CI runners are not oversubscribed by 16 outer + 8 nested workers.
    outer_workers = max(1, min(16, args.jobs))
    inner_jobs = 1 if args.jobs <= 4 else max(1, args.jobs // 2)
    with ThreadPoolExecutor(max_workers=outer_workers) as pool:
        fut_non_eva = pool.submit(check_non_eva)
        fut_v4 = pool.submit(check_v4_subsystems, inner_jobs)
        fut_v5 = pool.submit(check_v5_subsystems, inner_jobs)
        fut_hk = pool.submit(check_hptmap_kernel)
        fut_v6 = pool.submit(check_v6_subsystems)
        fut_ee = pool.submit(check_eva_ext)
        fut_v7 = pool.submit(check_eva_core_v7)
        fut_v8a = pool.submit(check_wp_full_v8)
        fut_v8b = pool.submit(check_cil_acsl_full_v8)
        fut_v9a = pool.submit(check_wp_gap_v9)
        fut_v9b = pool.submit(check_eva_gap_v9)
        fut_v10 = pool.submit(check_eva_tail_v10)
        fut_v10b = pool.submit(check_glue_v10)
        fut_v11 = pool.submit(check_kernel_v11)
        fut_v18 = pool.submit(check_pipeline_compat_v18)
        fut_caw = pool.submit(check_class_a_workloads)
        non_eva_res = fut_non_eva.result()
        v4_res = fut_v4.result()
        v5_res = fut_v5.result()
        hk_res = fut_hk.result()
        v6_res = fut_v6.result()
        ee_res = fut_ee.result()
        v7_res = fut_v7.result()
        v8a_res = fut_v8a.result()
        v8b_res = fut_v8b.result()
        v9a_res = fut_v9a.result()
        v9b_res = fut_v9b.result()
        v10_res = fut_v10.result()
        v10b_res = fut_v10b.result()
        v11_res = fut_v11.result()
        v18_res = fut_v18.result()
        caw_res = fut_caw.result()
    print(
        f"[assess] non-eva v3: {'PASS' if non_eva_res['passed'] else 'FAIL'} "
        f"({non_eva_res['cases_passed']}/{non_eva_res['cases_total']})",
        flush=True,
    )
    print(
        f"[assess] v4 subsystems: {'PASS' if v4_res['passed'] else 'FAIL'} "
        f"({v4_res['cases_passed']}/{v4_res['cases_total']}, crashes={v4_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] v5 subsystems: {'PASS' if v5_res['passed'] else 'FAIL'} "
        f"({v5_res['cases_passed']}/{v5_res['cases_total']}, crashes={v5_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] hptmap_kernel: {'PASS' if hk_res['passed'] else 'FAIL'} "
        f"(defects {hk_res['defects_passed']}/{hk_res['defects_total']}, "
        f"controls {hk_res['controls_passed']}/{hk_res['controls_total']}, "
        f"stresses {hk_res['stresses_passed']}/{hk_res['stresses_total']})",
        flush=True,
    )
    print(
        f"[assess] v6 subsystems: {'PASS' if v6_res['passed'] else 'FAIL'} "
        f"({v6_res['cases_passed']}/{v6_res['cases_total']}, "
        f"roundtrips {v6_res['roundtrips_passed']}/{v6_res['roundtrips_total']}, "
        f"libc_sanity={v6_res['libc_sanity_passed']}, crashes={v6_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] eva_ext (8 cores): {'PASS' if ee_res['passed'] else 'FAIL'} "
        f"(defects {ee_res['defects_passed']}/{ee_res['cases_total']}, "
        f"controls {ee_res['controls_passed']}/{ee_res['cases_total']}, crashes={ee_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] eva_core_v7 (8 cores): {'PASS' if v7_res['passed'] else 'FAIL'} "
        f"(defects {v7_res['defects_passed']}/{v7_res['cases_total']}, "
        f"controls {v7_res['controls_passed']}/{v7_res['cases_total']}, crashes={v7_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] wp_full_v8 (3 cores): {'PASS' if v8a_res['passed'] else 'FAIL'} "
        f"(defects {v8a_res['defects_passed']}/{v8a_res['cases_total']}, "
        f"controls {v8a_res['controls_passed']}/{v8a_res['cases_total']}, crashes={v8a_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] cil_acsl_full_v8 (3 cores): {'PASS' if v8b_res['passed'] else 'FAIL'} "
        f"(defects {v8b_res['defects_passed']}/{v8b_res['cases_total']}, "
        f"controls {v8b_res['controls_passed']}/{v8b_res['cases_total']}, "
        f"oracle_parity={v8b_res['oracle_passed']}, crashes={v8b_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] wp_gap_v9 (1 core): {'PASS' if v9a_res['passed'] else 'FAIL'} "
        f"(defects {v9a_res['defects_passed']}/{v9a_res['cases_total']}, "
        f"controls {v9a_res['controls_passed']}/{v9a_res['cases_total']}, crashes={v9a_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] eva_gap_v9 (1 core + 24 Section 3B): {'PASS' if v9b_res['passed'] else 'FAIL'} "
        f"(defects {v9b_res['defects_passed']}/{v9b_res['cases_total']}, "
        f"controls {v9b_res['controls_passed']}/{v9b_res['cases_total']}, "
        f"glue_24={v9b_res['glue_probe_passed']}, crashes={v9b_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] eva_tail_v10 (native Eva tail): {'PASS' if v10_res['passed'] else 'FAIL'} "
        f"(defects {v10_res['defects_passed']}/{v10_res['cases_total']}, "
        f"controls {v10_res['controls_passed']}/{v10_res['cases_total']}, "
        f"smoke {v10_res['cli_smoke_passed']}/{v10_res['cli_smoke_total']}, crashes={v10_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] glue_v10 (13 non-eva Rocq + v4/v6/engine + #180): {'PASS' if v10b_res['passed'] else 'FAIL'} "
        f"(cases {v10b_res['defects_passed']}/{v10b_res['cases_total']}, "
        f"probes {v10b_res['standalone_passed']}/{v10b_res['standalone_total']}, "
        f"smoke {v10b_res['cli_smoke_passed']}/{v10b_res['cli_smoke_total']}, crashes={v10b_res['crashes']})",
        flush=True,
    )
    print(
        f"[assess] kernel_v11 (Track 2 297 abstract_interp ops + #440/#442/#443/#444): {'PASS' if v11_res['passed'] else 'FAIL'} "
        f"(probes {v11_res['probe_passed']}/{v11_res['probe_total']}, "
        f"C99 reproducers {v11_res['c_reproducers_passed']}/{v11_res['c_reproducers_total']})",
        flush=True,
    )
    print(
        f"[assess] pipeline_compat_v18 (19 Bucket 2+3 pairs): {'PASS' if v18_res['passed'] else 'FAIL'} "
        f"(pairs {v18_res['pairs_passed']}/{v18_res['pairs_total']})",
        flush=True,
    )
    print(
        f"[assess] class_a_workloads: {'PASS' if caw_res['passed'] else 'FAIL'} "
        f"({caw_res['cases_passed']}/{caw_res['cases_total']}, crashes={caw_res['crashes']})",
        flush=True,
    )

    # 7. Optional upstream ptests
    ptests_res = None
    if args.ptests:
        print(
            f"[assess] running {len(PTESTS_SUITES)} upstream ptests suites...",
            flush=True,
        )
        ptests_res = check_ptests(args.jobs)
        print(
            f"[assess] ptests: {'PASS' if ptests_res['passed'] else 'FAIL'} "
            f"({ptests_res['identical_cases']}/{ptests_res['total_cases']} identical, "
            f"{ptests_res['classified_soundness_fixes']} soundness, "
            f"{ptests_res['classified_precision_diffs']} precision, "
            f"{len(ptests_res['known_unattributed_diffs'])} known unattributed, "
            f"{len(ptests_res['unexpected_diffs'])} unexpected)",
            flush=True,
        )
        if ptests_res["known_unattributed_diffs"]:
            print(
                f"[assess] ptests: {len(ptests_res['known_unattributed_diffs'])} known "
                "unattributed differences (attribution none; reported, not a failure):",
                flush=True,
            )
            for r in ptests_res["known_unattributed_diffs"]:
                print(
                    f"[assess]   {r['case']} (changes at the step of {r.get('layer') or '-'})",
                    flush=True,
                )
        for u in ptests_res["unexpected_diffs"]:
            print(f"[assess]   unexpected: {u}", flush=True)

    checks = [
        manifest_res["passed"],
        builtin_res["passed"],
        kernel_res["passed"],
        eva_res["passed"],
        fullstack_res["passed"],
        non_eva_res["passed"],
        v4_res["passed"],
        v5_res["passed"],
        hk_res["passed"],
        v6_res["passed"],
        ee_res["passed"],
        v7_res["passed"],
        v8a_res["passed"],
        v8b_res["passed"],
        v9a_res["passed"],
        v9b_res["passed"],
        v10_res["passed"],
        v10b_res["passed"],
        v11_res["passed"],
        v18_res["passed"],
        caw_res["passed"],
    ]
    if ptests_res is not None:
        checks.append(ptests_res["passed"])

    report = {
        "frama_c_version": frama_c_version,
        "fork_commit": fork_commit,
        "overall_passed": all(checks),
        "elapsed_seconds": round(time.perf_counter() - t0, 2),
        "manifest_audit": manifest_res,
        "builtin_domains": builtin_res,
        "kernel": kernel_res,
        "eva_domains_and_engine": eva_res,
        "simultaneous_fullstack": fullstack_res,
        "non_eva": non_eva_res,
        "v4_subsystems": v4_res,
        "v5_subsystems": v5_res,
        "hptmap_kernel": hk_res,
        "v6_subsystems": v6_res,
        "eva_ext": ee_res,
        "eva_core_v7": v7_res,
        "wp_full_v8": v8a_res,
        "cil_acsl_full_v8": v8b_res,
        "wp_gap_v9": v9a_res,
        "eva_gap_v9": v9b_res,
        "eva_tail_v10": v10_res,
        "glue_v10": v10b_res,
        "kernel_v11": v11_res,
        "pipeline_compat_v18": v18_res,
        "class_a_workloads": caw_res,
        "ptests": ptests_res,
    }

    md = render_markdown(report)
    if args.json_out:
        args.json_out.parent.mkdir(parents=True, exist_ok=True)
        args.json_out.write_text(
            json.dumps(report, indent=2) + "\n", encoding="utf-8", newline="\n"
        )
    if args.md_out:
        args.md_out.parent.mkdir(parents=True, exist_ok=True)
        args.md_out.write_text(md, encoding="utf-8", newline="\n")

    print("\n" + md)
    return 0 if report["overall_passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
