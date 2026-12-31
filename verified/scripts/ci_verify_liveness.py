#!/usr/bin/env python3
"""CI verification gates for static wiring audit (.cmt Typedtree) and instrumented live coverage.

Runs in Verified Fork CI using the pinned `tools/ledger` scripts fetched from
`Frama-C-verification` at `VERIFIED_MANIFEST.json`'s `source_commit`:

  1. `wiring`: compiles `wiring_audit.ml`, scans all `_build/default/**/*.cmt`
     files, summarizes with `wiring.summarize`, and asserts zero unreadable
     typed trees and zero flagged wiring-audit sites (including all S1/S2 cores).
  2. `coverage`: wraps every extracted module via `coverage_instrument.py apply`,
     rebuilds and installs Frama-C, runs the smoke check, assessment harness, and
     upstream ptests suites under `FC_VERIFIED_COVERAGE_DIR`, asserts identical
     verdicts vs the uninstrumented baseline report (except `manifest_audit`),
     collects `live_coverage.json`, and asserts zero uninstrumented functions.
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

FORK_ROOT = Path(__file__).resolve().parents[2]
MANIFEST_PATH = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"
TIMES = ("elapsed", "seconds", "summary", "tail")

S1_S2_CORE_PREFIXES = (
    "Ival_core",
    "Fval_core",
    "Offsetmap_core",
    "Cvalue_core",
    "Model_core",
    "Hptmap_core",
    "Octagons_",
    "Gauges_",
    "Equality_",
    "Multidim_glue_",
    "Bitwise_offsm_",
    "Taint_",
    "Symbolic_locs_",
    "Inout_sign_",
)


def _in_opam(*cmd: str) -> list[str]:
    """Run `cmd` inside the active opam environment without failing on local `_opam` switches."""
    if os.environ.get("OPAM_SWITCH_PREFIX"):
        return list(cmd)
    return ["opam", "exec", "--", *cmd]


def _run(
    cmd: list[str],
    cwd: Path | None = None,
    env: dict[str, str] | None = None,
    check: bool = True,
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(cwd) if cwd else None,
        env=env,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
        check=check,
    )


def _manifest_digest(fork: Path) -> str:
    manifest = json.loads((fork / "verified" / "VERIFIED_MANIFEST.json").read_text(encoding="utf-8"))
    digest = hashlib.sha256()
    for entry in sorted(manifest["files"], key=lambda e: e["path"]):
        digest.update(f"{entry['path']}\0{entry['sha256']}\n".encode())
    for layer in sorted(manifest.get("patched_upstream_files", {})):
        for path in sorted(manifest["patched_upstream_files"][layer]):
            content = (fork / path).read_bytes().replace(b"\r\n", b"\n")
            digest.update(f"{layer}\0{path}\0{hashlib.sha256(content).hexdigest()}\n".encode())
    return digest.hexdigest()


def _timeless(value: Any) -> Any:
    if isinstance(value, dict):
        return {k: _timeless(v) for k, v in value.items() if not any(t in k for t in TIMES)}
    if isinstance(value, list):
        return [_timeless(v) for v in value]
    return value


def _scalars(section: Any) -> dict[str, Any]:
    if not isinstance(section, dict):
        return {"value": section}
    return {
        key: (value if not isinstance(value, (list, dict)) else f"{type(value).__name__} of {len(value)}")
        for key, value in section.items()
        if not any(t in key for t in TIMES)
    }


def _compare_reports(base: dict[str, Any], harness: dict[str, Any], ptests: dict[str, Any]) -> dict[str, Any]:
    expected = ["manifest_audit"]
    identical: list[str] = []
    different: dict[str, Any] = {}
    for key in sorted(base):
        if key in ("elapsed_seconds", "fork_commit", "ptests", "overall_passed"):
            continue
        a, b = _scalars(base[key]), _scalars(harness.get(key))
        if a == b:
            identical.append(key)
        else:
            different[key] = {k: [a.get(k), b.get(k)] for k in sorted(set(a) | set(b)) if a.get(k) != b.get(k)}
    tallies = ("total_cases", "identical_cases", "classified_soundness_fixes", "classified_precision_diffs")
    base_ptests = base.get("ptests") or {}
    return {
        "baseline": "build-and-assess uninstrumented report on the same commit",
        "sections_identical": identical,
        "sections_different": different,
        "expected_differences": expected,
        "unexpected_differences": sorted(set(different) - set(expected)),
        "upstream_suites_identical": _timeless(base_ptests) == _timeless(ptests),
        "upstream_suites": {
            "baseline": {k: base_ptests.get(k) for k in tallies}
            | {"unexpected_diffs": len(base_ptests.get("unexpected_diffs", []))},
            "instrumented": {k: ptests.get(k) for k in tallies}
            | {"unexpected_diffs": len(ptests.get("unexpected_diffs", []))},
        },
    }


def cmd_wiring(args: argparse.Namespace) -> int:
    ledger_dir = Path(args.verification_repo).resolve() / "tools" / "ledger"
    audit_ml = ledger_dir / "wiring_audit.ml"
    if not audit_ml.is_file():
        raise SystemExit(f"missing {audit_ml}")
    sys.path.insert(0, str(ledger_dir))
    import wiring  # type: ignore[import-not-found]

    build_default = FORK_ROOT / "_build" / "default"
    if not build_default.is_dir():
        raise SystemExit(f"missing {build_default}: run `opam exec -- dune build @install` first")

    with tempfile.TemporaryDirectory(prefix="wiring-audit-ci-") as tmp:
        tmp_path = Path(tmp)
        audit_bin = tmp_path / "wiring_audit"
        raw_out = tmp_path / "raw_report.json"
        cmts_txt = tmp_path / "cmts.txt"

        compiled = _run(
            _in_opam(
                "ocamlfind",
                "ocamlopt",
                "-package",
                "compiler-libs.common",
                "-linkpkg",
                str(audit_ml),
                "-o",
                str(audit_bin),
            ),
            cwd=FORK_ROOT,
            check=False,
        )
        if compiled.returncode != 0:
            print(compiled.stdout[-2000:])
            print(compiled.stderr[-2000:], file=sys.stderr)
            return 1

        cmts = sorted(
            p.relative_to(build_default).as_posix()
            for p in build_default.rglob("*.cmt")
            if "/.ppx/" not in f"/{p.as_posix()}"
        )
        cmts_txt.write_text("\n".join(cmts) + "\n", encoding="utf-8", newline="\n")

        ran = _run([str(audit_bin), "--out", str(raw_out), "--cmt-list", str(cmts_txt)], cwd=build_default, check=False)
        if ran.returncode != 0:
            print(ran.stdout[-2000:])
            print(ran.stderr[-2000:], file=sys.stderr)
            return 1

        raw = json.loads(raw_out.read_text(encoding="utf-8"))
        unreadable = raw.get("unreadable", [])
        if unreadable or not raw.get("implementations_read"):
            print(f"FAIL: unreadable={len(unreadable)}, implementations_read={raw.get('implementations_read')}")
            return 1

        digest = _manifest_digest(FORK_ROOT)
        summary = wiring.summarize(raw, FORK_ROOT, digest, f"github-actions:{os.environ.get('GITHUB_RUN_ID', 'local')}")

    sites = summary.get("sites", [])
    s1_s2_flagged = [
        s
        for s in sites
        if any(
            app.get("callee", "").split(".")[-2].startswith(S1_S2_CORE_PREFIXES)
            for app in s.get("applications", [])
            if "." in app.get("callee", "")
        )
    ]

    out_path = Path(args.out)
    out_path.write_text(json.dumps(summary, indent=1, sort_keys=True) + "\n", encoding="utf-8", newline="\n")

    md_lines = [
        "## Wiring Audit (Typedtree `.cmt`)",
        "",
        "| Metric | Value |",
        "| :--- | ---: |",
        f"| Manifest digest | `{digest[:12]}` |",
        f"| `.cmt` files scanned | {len(cmts)} |",
        f"| Implementations read | {raw['implementations_read']} |",
        f"| Unreadable `.cmt` files | {len(unreadable)} |",
        f"| Distinct core functions called | {len(summary.get('functions', []))} |",
        f"| Flagged sites (S1/S2 cores) | {len(s1_s2_flagged)} |",
        f"| Flagged sites (all cores) | {len(sites)} |",
    ]
    if sites:
        md_lines.append("")
        md_lines.append("### Flagged Sites")
        for s in sites[:30]:
            md_lines.append(f"- `{s['file']}:{s['line']}` `{s['rule']}` in `{s['inside']}`")
    if args.md_out:
        Path(args.md_out).write_text("\n".join(md_lines) + "\n", encoding="utf-8", newline="\n")

    print(
        f"[wiring-audit] digest={digest[:12]} cmts={len(cmts)} impls={raw['implementations_read']} "
        f"functions={len(summary.get('functions', []))} s1_s2_flagged={len(s1_s2_flagged)} total_flagged={len(sites)}"
    )
    if s1_s2_flagged or sites:
        for s in sites[:20]:
            print(f"  FLAGGED: {s['file']}:{s['line']} {s['rule']} inside {s['inside']}")
        return 1
    return 0


def cmd_coverage(args: argparse.Namespace) -> int:
    ledger_dir = Path(args.verification_repo).resolve() / "tools" / "ledger"
    instrument_py = ledger_dir / "coverage_instrument.py"
    if not instrument_py.is_file():
        raise SystemExit(f"missing {instrument_py}")

    baseline = json.loads(Path(args.baseline).read_text(encoding="utf-8"))
    manifest = json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))
    digest = _manifest_digest(FORK_ROOT)
    print(f"[live-coverage] manifest digest={digest[:12]}", flush=True)

    apply_res = _run(_in_opam("python3", str(instrument_py), "apply", "--root", str(FORK_ROOT)), cwd=FORK_ROOT, check=False)
    print(apply_res.stdout.strip(), flush=True)
    if apply_res.returncode != 0:
        print(apply_res.stderr[-2000:], file=sys.stderr)
        return 1

    print("[live-coverage] rebuilding instrumented Frama-C...", flush=True)
    built = _run(_in_opam("dune", "build", "@install"), cwd=FORK_ROOT, check=False)
    if built.returncode != 0:
        print(built.stdout[-2000:])
        print(built.stderr[-2000:], file=sys.stderr)
        return 1

    prefix = os.environ.get("OPAM_SWITCH_PREFIX") or _run(["opam", "var", "prefix"], cwd=FORK_ROOT).stdout.strip()
    installed = _run(
        _in_opam("dune", "install", "--release", "--prefix", prefix), cwd=FORK_ROOT, check=False
    )
    if installed.returncode != 0:
        print(installed.stdout[-2000:])
        print(installed.stderr[-2000:], file=sys.stderr)
        return 1

    frama_c_ver = _run(_in_opam("frama-c", "-version"), cwd=FORK_ROOT).stdout.strip().splitlines()[-1]

    with tempfile.TemporaryDirectory(prefix="live-cov-ci-") as tmp:
        tmp_path = Path(tmp)
        smoke_dir = tmp_path / "smoke"
        harness_dir = tmp_path / "harness"
        ptests_dir = tmp_path / "ptests"
        for d in (smoke_dir, harness_dir, ptests_dir):
            d.mkdir()

        smoke_c = tmp_path / "smoke.c"
        smoke_c.write_text(
            "int t[10];\n"
            "int main(int n) { int s = 0; for (int i = 0; i < 10; i++) { t[i] = (i * 7) % 5; s += t[i] / (i + 1); } "
            "return s % (n | 1); }\n",
            encoding="utf-8",
            newline="\n",
        )
        env_smoke = {**os.environ, "FC_VERIFIED_COVERAGE_DIR": str(smoke_dir)}
        _run(_in_opam("frama-c", "-eva", str(smoke_c)), cwd=FORK_ROOT, env=env_smoke, check=False)
        smoke_files = list(smoke_dir.iterdir())
        print(f"[live-coverage] smoke count files={len(smoke_files)}", flush=True)
        if not smoke_files:
            print("FAIL: smoke analysis produced zero coverage count files", file=sys.stderr)
            return 1

        harness_json = tmp_path / "assessment_harness.json"
        harness_md = tmp_path / "assessment_harness.md"
        env_harness = {**os.environ, "FC_VERIFIED_COVERAGE_DIR": str(harness_dir)}
        # On the instrumented tree, manifest_audit is expected to fail by design, so check=False.
        _run(
            _in_opam(
                "python3",
                "verified/scripts/run_fork_assessment.py",
                "--jobs",
                str(args.jobs),
                "--json-out",
                str(harness_json),
                "--md-out",
                str(harness_md),
            ),
            cwd=FORK_ROOT,
            env=env_harness,
            check=False,
        )
        if not harness_json.is_file():
            print("FAIL: instrumented assessment harness wrote no JSON report", file=sys.stderr)
            return 1
        harness_data = json.loads(harness_json.read_text(encoding="utf-8"))

        ptests_json = tmp_path / "ptests.json"
        env_ptests = {**os.environ, "FC_VERIFIED_COVERAGE_DIR": str(ptests_dir)}
        ptests_code = (
            "import json, sys; sys.path.insert(0, 'verified/scripts'); "
            "import run_fork_assessment as a; "
            f"res = a.check_ptests({args.jobs}); "
            f"open({str(ptests_json)!r}, 'w', encoding='utf-8').write(json.dumps(res, indent=1))"
        )
        _run(_in_opam("python3", "-c", ptests_code), cwd=FORK_ROOT, env=env_ptests, check=True)
        ptests_data = json.loads(ptests_json.read_text(encoding="utf-8"))

        comparison = _compare_reports(baseline, harness_data, ptests_data)
        Path(args.comparison_out).write_text(
            json.dumps(comparison, indent=1, sort_keys=True) + "\n", encoding="utf-8", newline="\n"
        )

        collect_res = _run(
            _in_opam(
                "python3",
                str(instrument_py),
                "collect",
                "--root",
                str(FORK_ROOT),
                "--digest",
                digest,
                "--suite",
                f"harness={harness_dir}",
                "--suite",
                f"ptests={ptests_dir}",
                "--out",
                str(args.out),
                "--meta",
                f"image=github-actions:{os.environ.get('GITHUB_RUN_ID', 'local')}",
                "--meta",
                f"frama_c={frama_c_ver}",
                "--meta",
                f"taken_on={datetime.datetime.now(datetime.UTC).date().isoformat()}",
                "--meta",
                f"upstream_base_commit={manifest['upstream_base_commit']}",
            ),
            cwd=FORK_ROOT,
            check=False,
        )
        if collect_res.returncode != 0 or not Path(args.out).is_file():
            print(collect_res.stdout[-2000:])
            print(collect_res.stderr[-2000:], file=sys.stderr)
            return 1

    cov_data = json.loads(Path(args.out).read_text(encoding="utf-8"))
    rows = cov_data.get("functions", [])
    totals = cov_data.get("totals", {})
    # `verified/fc_certc` is built standalone outside dune (via coverage_certc.py).
    uninstrumented = [
        r
        for r in rows
        if r.get("kind") == "function" and not r.get("instrumented") and r.get("directory") != "verified/fc_certc"
    ]
    called_any = [r for r in rows if r.get("calls")]
    called_analyses = int(totals.get("functions_called_in_an_analysis", 0))
    clean = (
        not comparison["unexpected_differences"]
        and bool(comparison["upstream_suites_identical"])
        and len(uninstrumented) == 0
    )

    md_lines = [
        "## Instrumented Live Coverage",
        "",
        "| Metric | Value |",
        "| :--- | ---: |",
        f"| Manifest digest | `{digest[:12]}` |",
        f"| Functions tracked (dune + tools) | {int(totals.get('functions', len(rows)))} |",
        f"| Uninstrumented dune functions | {len(uninstrumented)} |",
        f"| Functions called (any process) | {len(called_any)} |",
        f"| Functions called in analyses | {called_analyses} |",
        f"| Harness sections identical | {len(comparison['sections_identical'])} |",
        f"| Unexpected harness diffs | {len(comparison['unexpected_differences'])} |",
        f"| Upstream ptests identical under instrumentation | {comparison['upstream_suites_identical']} |",
    ]
    if args.md_out:
        Path(args.md_out).write_text("\n".join(md_lines) + "\n", encoding="utf-8", newline="\n")

    print(
        f"[live-coverage] digest={digest[:12]} tracked={int(totals.get('functions', len(rows)))} "
        f"uninstrumented_dune={len(uninstrumented)} called_any={len(called_any)} "
        f"called_analyses={called_analyses} unexpected_diffs={comparison['unexpected_differences']} "
        f"ptests_identical={comparison['upstream_suites_identical']}"
    )
    for sec in comparison["unexpected_differences"]:
        sec_data = harness_data.get(sec)
        if isinstance(sec_data, dict):
            fails = sec_data.get("failures") or sec_data.get("runner_errors") or []
            print(f"[live-coverage] unexpected diff detail for {sec}: {json.dumps(fails[:10], default=str)[:1500]}")
    return 0 if clean else 1


def main() -> int:
    parser = argparse.ArgumentParser(description="Fork CI wiring-audit and live-coverage gates.")
    sub = parser.add_subparsers(dest="command", required=True)

    p_wire = sub.add_parser("wiring", help="Run Typedtree .cmt wiring audit.")
    p_wire.add_argument("--verification-repo", required=True)
    p_wire.add_argument("--out", default="wiring_audit_ci.json")
    p_wire.add_argument("--md-out", default="wiring_audit_ci.md")
    p_wire.set_defaults(func=cmd_wiring)

    p_cov = sub.add_parser("coverage", help="Run instrumented live coverage and compare with baseline.")
    p_cov.add_argument("--verification-repo", required=True)
    p_cov.add_argument("--baseline", required=True)
    p_cov.add_argument("--jobs", type=int, default=4)
    p_cov.add_argument("--out", default="live_coverage_ci.json")
    p_cov.add_argument("--comparison-out", default="coverage_comparison_ci.json")
    p_cov.add_argument("--md-out", default="live_coverage_ci.md")
    p_cov.set_defaults(func=cmd_coverage)

    args = parser.parse_args()
    return int(args.func(args))


if __name__ == "__main__":
    sys.exit(main())
