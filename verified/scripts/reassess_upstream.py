#!/usr/bin/env python3
"""Upstream Frama-C trial-merge and re-assessment helper for GitHub Actions.

Handles both:
  - origin/master (which shares linear snapshot history with verified-main), and
  - live upstream commits fetched shallowly from git.frama-c.com/pub/frama-c.git
    (avoiding CEA's 2014 301 MB historical blob) by constructing an exact local
    3-way merge commit whose parent is origin/master and whose tree is
    FETCH_HEAD^{tree}.

Subcommands:
  prepare --target-ref REF --base-branch origin/master --out-json PATH --github-output PATH
  report  --merge-json PATH [--assess-json PATH] [--build-ok true|false] --md-out PATH --json-out PATH

report exits 1 on a merge conflict, a failed build, a failed check or any
manifest audit error. It exits 0 with verdict PATCH_REBASE_NEEDED when the
manifest audit reported only layer patch sections to rebase onto the upstream
target and every other check passed: the sections are listed in the report
and in its JSON, and the workflow neither fails nor opens an issue.
"""

from __future__ import annotations

import argparse
import json
import subprocess
from pathlib import Path
from typing import Any

from run_fork_assessment import render_known_unattributed

FORK_ROOT = Path(__file__).resolve().parents[2]
MANIFEST_PATH = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"


def git(*args: str, check: bool = False) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", "-C", str(FORK_ROOT), *args],
        capture_output=True,
        text=True,
        check=check,
    )


def cmd_prepare(args: argparse.Namespace) -> int:
    manifest = json.loads(MANIFEST_PATH.read_text(encoding="utf-8"))
    patched_files = sorted(
        {
            f
            for files in manifest.get("patched_upstream_files", {}).values()
            for f in files
        }
    )

    head_sha = git("rev-parse", "HEAD", check=True).stdout.strip()
    target_sha = git("rev-parse", args.target_ref, check=True).stdout.strip()
    base_sha = git("rev-parse", args.base_branch, check=True).stdout.strip()

    target_tree = git("rev-parse", f"{target_sha}^{{tree}}", check=True).stdout.strip()
    base_tree = git("rev-parse", f"{base_sha}^{{tree}}", check=True).stdout.strip()

    target_subject = git(
        "log", "-1", "--format=%s", target_sha, check=True
    ).stdout.strip()
    target_date = git(
        "log", "-1", "--format=%ci", target_sha, check=True
    ).stdout.strip()

    # Check if target_sha shares commit history with HEAD (e.g., origin/master)
    mb_proc = git("merge-base", "HEAD", target_sha)
    if mb_proc.returncode == 0 and mb_proc.stdout.strip():
        merge_base = mb_proc.stdout.strip()
        merge_target = target_sha
        ahead_upstream = int(
            git(
                "rev-list", "--count", f"{merge_base}..{target_sha}", check=True
            ).stdout.strip()
        )
        changed_upstream = [
            line
            for line in git(
                "diff", "--name-only", f"{merge_base}..{target_sha}", check=True
            ).stdout.splitlines()
            if line.strip()
        ]
    else:
        # Live upstream commit fetched from git.frama-c.com/pub/frama-c.git.
        # origin/master's merge-base with HEAD holds the exact tree of our fork's
        # upstream base commit, so a synthetic commit with parent=merge_base and
        # tree=target_tree produces an exact 3-way Git merge.
        merge_base = git("merge-base", "HEAD", base_sha, check=True).stdout.strip()
        changed_upstream = [
            line
            for line in git(
                "diff", "--name-only", f"{merge_base}^{{tree}}", target_tree, check=True
            ).stdout.splitlines()
            if line.strip()
        ]
        # Count upstream commits if upstream_base_commit is reachable in shallow fetch
        up_base = manifest.get("upstream_base_commit", "")
        cnt_proc = (
            git("rev-list", "--count", f"{up_base}..{target_sha}") if up_base else None
        )
        if cnt_proc and cnt_proc.returncode == 0 and cnt_proc.stdout.strip().isdigit():
            ahead_upstream = int(cnt_proc.stdout.strip())
        else:
            ahead_upstream = 0 if target_tree == base_tree else 1

        if (
            target_tree
            == git("rev-parse", f"{merge_base}^{{tree}}", check=True).stdout.strip()
        ):
            merge_target = merge_base
        else:
            merge_target = git(
                "-c",
                "user.name=reassess-bot",
                "-c",
                "user.email=reassess@users.noreply.github.com",
                "commit-tree",
                target_tree,
                "-p",
                merge_base,
                "-m",
                f"Upstream snapshot {target_sha[:12]}",
                check=True,
            ).stdout.strip()

    touched_patched = sorted(set(changed_upstream) & set(patched_files))

    conflicts: list[str] = []
    merge_output = ""
    if not changed_upstream:
        merge_status = "up_to_date"
    else:
        proc = git(
            "-c",
            "user.name=reassess-bot",
            "-c",
            "user.email=reassess@users.noreply.github.com",
            "merge",
            "--no-commit",
            "--no-ff",
            merge_target,
        )
        merge_output = (proc.stdout + "\n" + proc.stderr).strip()
        if proc.returncode == 0:
            merge_status = "clean"
        else:
            merge_status = "conflict"
            conflicts = [
                line
                for line in git(
                    "diff", "--name-only", "--diff-filter=U"
                ).stdout.splitlines()
                if line.strip()
            ]
            git("merge", "--abort")

    payload: dict[str, Any] = {
        "head_sha": head_sha,
        "target_ref": args.target_ref,
        "target_sha": target_sha,
        "target_tree": target_tree,
        "target_subject": target_subject,
        "target_date": target_date,
        "merge_base": merge_base,
        "upstream_commits_ahead": ahead_upstream,
        "upstream_files_changed": len(changed_upstream),
        "touched_patched_files": touched_patched,
        "merge_status": merge_status,
        "conflicts": conflicts,
        "merge_output": merge_output[-4000:],
    }

    out_path = Path(args.out_json)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(
        json.dumps(payload, indent=2) + "\n", encoding="utf-8", newline="\n"
    )

    if args.github_output:
        gh_out = Path(args.github_output)
        with gh_out.open("a", encoding="utf-8", newline="\n") as fh:
            fh.write(f"merge_status={merge_status}\n")
            fh.write(f"target_sha={target_sha}\n")
            fh.write(f"upstream_commits_ahead={ahead_upstream}\n")
            fh.write(f"conflict_count={len(conflicts)}\n")

    print(
        f"[reassess] target={target_sha[:12]} (+{ahead_upstream} commits, "
        f"{len(changed_upstream)} files changed, {len(touched_patched)} patched files touched), "
        f"merge_status={merge_status}, conflicts={len(conflicts)}"
    )
    return 0


def md_cell(value: Any) -> str:
    """One Markdown table cell: one line, pipes escaped."""
    return " ".join(str(value).split()).replace("|", "\\|")


def only_rebase_needed(assess_data: dict[str, Any]) -> bool:
    """The manifest audit failed only on layer patch sections to rebase.

    True when every other check of the assessment passed and the audit
    reported sections to rebase onto the upstream target and no other error.
    """
    m = assess_data.get("manifest_audit") or {}
    if m.get("passed") or m.get("errors") or not m.get("rebase_needed"):
        return False
    return all(
        section["passed"]
        for name, section in assess_data.items()
        if name != "manifest_audit" and isinstance(section, dict) and "passed" in section
    )


def manifest_findings(m: dict[str, Any]) -> list[str]:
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


def cmd_report(args: argparse.Namespace) -> int:
    merge_data = json.loads(Path(args.merge_json).read_text(encoding="utf-8"))
    assess_data = None
    if args.assess_json and Path(args.assess_json).is_file():
        assess_data = json.loads(Path(args.assess_json).read_text(encoding="utf-8"))

    merge_status = merge_data["merge_status"]
    build_ok = args.build_ok.lower() == "true"
    assess_ok = bool(assess_data and assess_data.get("overall_passed"))

    if merge_status == "conflict":
        verdict = "CONFLICT"
        overall_ok = False
    elif not build_ok:
        verdict = "BUILD_FAILED"
        overall_ok = False
    elif assess_data is not None and only_rebase_needed(assess_data):
        # The trial merge, the build and every check passed; only layer patch
        # sections must be rebased before the fork's upstream base advances.
        # The run reports them and does not fail.
        verdict = "PATCH_REBASE_NEEDED"
        overall_ok = True
    elif not assess_ok:
        verdict = "ASSESSMENT_FAILED"
        overall_ok = False
    else:
        verdict = "PASS"
        overall_ok = True

    rebase_needed: list[str] = []
    if assess_data is not None:
        rebase_needed = list((assess_data.get("manifest_audit") or {}).get("rebase_needed") or [])

    lines = [
        "# Upstream Frama-C Re-Assessment Report",
        "",
        f"- **Verdict:** `{verdict}`",
    ]
    if verdict == "PATCH_REBASE_NEEDED":
        lines.append(
            f"- **Layer patch sections to rebase before the fork's upstream base advances:** "
            f"`{len(rebase_needed)}` (listed under Manifest Audit Findings; the trial merge, "
            "the build and every check passed, so the run does not fail)"
        )
    lines += [
        f"- **Fork `verified-main` HEAD:** `{merge_data['head_sha'][:12]}`",
        f"- **Upstream target (`{merge_data['target_ref']}`):** `{merge_data['target_sha'][:12]}` ({merge_data['target_date']})",
        f"- **Upstream commit subject:** `{merge_data['target_subject']}`",
        f"- **Upstream delta:** `{merge_data['upstream_commits_ahead']}` commit(s), `{merge_data['upstream_files_changed']}` file(s) changed",
        f"- **Patched fork files touched upstream:** `{len(merge_data['touched_patched_files'])}`",
        f"- **Trial merge status:** `{merge_status}`",
        "",
    ]

    if merge_data["touched_patched_files"]:
        lines.append("## Patched Upstream Files Modified Upstream")
        for f in merge_data["touched_patched_files"]:
            lines.append(f"- `{f}`")
        lines.append("")

    if merge_data["conflicts"]:
        lines.append("## Merge Conflicts")
        for f in merge_data["conflicts"]:
            lines.append(f"- `{f}`")
        lines.append("")

    if assess_data is not None:
        lines.append("## Build & Verification Summary")
        lines.append("")
        lines.append("| Check | Result | Details |")
        lines.append("| :--- | :---: | :--- |")

        def add_row(name: str, ok: bool, detail: str, result: str = "") -> None:
            shown = result or ("PASS" if ok else "FAIL")
            lines.append(f"| {name} | `{shown}` | {detail} |")

        add_row(
            "Merged build (`dune build @install`)",
            build_ok,
            "Release install verified" if build_ok else "Build failed",
        )
        m = assess_data["manifest_audit"]
        add_row(
            "Manifest & extraction hygiene",
            m["passed"],
            md_cell(m["summary"]),
            "REBASE NEEDED" if verdict == "PATCH_REBASE_NEEDED" else "",
        )
        b = assess_data["builtin_domains"]
        add_row(
            "Built-in verified Eva domains",
            b["passed"],
            f"{len(b['found'])}/8 registered",
        )
        k = assess_data["kernel"]
        add_row(
            "Kernel probes + Track 2 Eva",
            k["passed"],
            f"probes {k['probes_passed']}/{k['probes_total']}, Eva {k['eva_passed']}/{k['eva_total']}",
        )
        e = assess_data["eva_domains_and_engine"]
        add_row(
            "Eva domains + Engine hooks",
            e["passed"],
            f"Track 1 {e['track1_passed']}/{e['track1_total']}, Engine {e['engine_passed']}/{e['engine_total']}",
        )
        fs = assess_data["simultaneous_fullstack"]
        add_row(
            "Simultaneous 8-domain full-stack",
            fs["passed"],
            f"{fs['cases_passed']}/{fs['cases_total']} sound, {fs['crashes']} crashes",
        )
        ne = assess_data["non_eva"]
        add_row(
            "Non-Eva v3 (RTE, ACSL, CIL, WP/Why3)",
            ne["passed"],
            f"{ne['cases_passed']}/{ne['cases_total']} sound",
        )
        v4 = assess_data.get("v4_subsystems")
        if v4 is not None:
            add_row(
                "v4 Subsystems (Parser, KernelSpec, WpBackend, FPS)",
                v4["passed"],
                f"{v4['cases_passed']}/{v4['cases_total']} sound, {v4['crashes']} crashes",
            )
        pt = assess_data.get("ptests")
        if pt is not None:
            add_row(
                f"Upstream ptests ({len(pt.get('per_suite', {}))} suites)",
                pt["passed"],
                f"{pt['identical_cases']}/{pt['total_cases']} identical, "
                f"{pt['classified_soundness_fixes']} soundness, "
                f"{pt['classified_precision_diffs']} precision, "
                f"{len(pt.get('known_unattributed_diffs', []))} known unattributed, "
                f"{len(pt['unexpected_diffs'])} unexpected",
            )
            if pt["unexpected_diffs"]:
                lines.append("")
                lines.append("### Unexpected `ptests` Differences")
                for u in pt["unexpected_diffs"][:30]:
                    lines.append(f"- `{u}`")
            lines.extend(render_known_unattributed(pt))
        lines.extend(manifest_findings(m))
    elif merge_status != "conflict":
        lines.append("## Build & Verification Summary")
        lines.append("")
        lines.append(f"- **Merged build:** `{'PASS' if build_ok else 'FAIL'}`")
        lines.append("- Assessment did not complete.")

    md = "\n".join(lines) + "\n"
    Path(args.md_out).write_text(md, encoding="utf-8", newline="\n")

    combined = {
        "verdict": verdict,
        "overall_ok": overall_ok,
        "rebase_needed": rebase_needed,
        "build_ok": build_ok,
        "merge": merge_data,
        "assessment": assess_data,
    }
    Path(args.json_out).write_text(
        json.dumps(combined, indent=2) + "\n", encoding="utf-8", newline="\n"
    )
    print(md)
    return 0 if overall_ok else 1


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_prep = sub.add_parser("prepare")
    p_prep.add_argument("--target-ref", required=True)
    p_prep.add_argument("--base-branch", default="origin/master")
    p_prep.add_argument("--out-json", required=True)
    p_prep.add_argument("--github-output", default="")

    p_rep = sub.add_parser("report")
    p_rep.add_argument("--merge-json", required=True)
    p_rep.add_argument("--assess-json", default="")
    p_rep.add_argument("--build-ok", default="false")
    p_rep.add_argument("--md-out", required=True)
    p_rep.add_argument("--json-out", required=True)

    args = parser.parse_args()
    if args.cmd == "prepare":
        return cmd_prepare(args)
    return cmd_report(args)


if __name__ == "__main__":
    raise SystemExit(main())
