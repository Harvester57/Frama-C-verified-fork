#!/usr/bin/env python3
"""Write the generated blocks of README.md from files committed in this repository.

    python3 verified/scripts/render_readme.py            # rewrite the blocks
    python3 verified/scripts/render_readme.py --check    # exit 1 if a rewrite would change README.md

A block sits between `<!-- BEGIN GENERATED: <id> (...) -->` and `<!-- END GENERATED: <id> -->`.
Every figure of a block is computed here from `verified/VERIFIED_MANIFEST.json`, the tuple
`PTESTS_SUITES` of `run_fork_assessment.py` or `verified/tests/ptests_classification.json`. The
wording of the assessment item follows that file's input: entries with an `attribution` come from
the generated classification files of Frama-C-Verification, the others from its legacy lists.
Nothing about the Rocq proofs is restated: that is the README of Frama-C-Verification, which
computes its figures from its own evidence ledger. Text outside the blocks carries no figure about
this fork; the sections below "Upstream Frama-C Overview" are upstream's own README.
"""

from __future__ import annotations

import ast
import json
import re
import sys
from collections import Counter
from pathlib import Path

FORK_ROOT = Path(__file__).resolve().parents[2]
README = FORK_ROOT / "README.md"
MANIFEST = FORK_ROOT / "verified" / "VERIFIED_MANIFEST.json"
CLASSIFICATION = FORK_ROOT / "verified" / "tests" / "ptests_classification.json"
ASSESSMENT = FORK_ROOT / "verified" / "scripts" / "run_fork_assessment.py"
VERIFICATION_REPO = "https://github.com/Harvester57/Frama-C-verification"

LAYERS = {
    "kernel": "Kernel abstract-interpretation values (`src/kernel/services/abstract_interp/`)",
    "hptmap_kernel": "`Hptmap` / `Hptset` (`src/lib/utils/`)",
    "engine": "Eva engine hooks (taint, memexec, partitioning)",
    "eva_domains": "Opt-in Eva domains (`plugins/verified_eva_domains/`)",
    "eva_ext": "Eva builtins, logic evaluation, traces, numerors, mthread",
    "eva_v7": "Eva infrastructure, glue, evaluation and transfer",
    "eva_gap_v9": "Eva gap layer",
    "eva_tail_v10": "Eva tail layer",
    "non_eva": "WP/Qed, E-ACSL, CIL, RTE, kernel specification",
    "v4": "Parser, WP back end, From/PDG/Slicing",
    "v5": "E-ACSL extensions, CIL transformations, specialized plug-ins",
    "v6": "Kernel analyses, variadic, printer, `share/libc`",
    "wp_gap_v9": "WP gap layer",
    "fc_certc": "`fc-certc` checker (`verified/fc_certc/`)",
}


def ptests_suites() -> int:
    """Length of the tuple `PTESTS_SUITES` in run_fork_assessment.py, read without importing it."""
    tree = ast.parse(ASSESSMENT.read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
            isinstance(t, ast.Name) and t.id == "PTESTS_SUITES" for t in node.targets
        ):
            return len(ast.literal_eval(node.value))
    raise SystemExit("render_readme: PTESTS_SUITES not found in run_fork_assessment.py")


def blocks() -> dict[str, str]:
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    files = manifest["files"]
    kinds = Counter(entry["kind"] for entry in files)
    extracted = [entry for entry in files if entry["kind"] == "extracted_core"]
    modules = [entry for entry in extracted if entry["path"].endswith(".mli")]
    directories = {str(Path(entry["path"]).parent) for entry in modules}
    patched = {
        path for paths in manifest["patched_upstream_files"].values() for path in paths
    }
    rebuilt = manifest.get("patched_upstream_sha256", {})
    not_applied = manifest.get("patched_upstream_not_applied", {})
    domains = manifest["builtin_eva_domains"]
    version = (FORK_ROOT / "VERSION").read_text(encoding="utf-8").strip()
    classification = json.loads(CLASSIFICATION.read_text(encoding="utf-8"))
    categories = Counter(
        str(entry.get("category", entry.get("class", "unclassified")))
        for entry in classification.values()
    )

    headline = "\n".join(
        [
            (
                f"A directly compilable fork of [Frama-C](https://frama-c.com) (`VERSION` `{version}`, upstream base commit "
                f"`{manifest['upstream_base_commit'][:10]}`). It carries `{len(modules)}` OCaml modules that "
                f"[Harvester57/Frama-C-verification]({VERIFICATION_REPO}) extracts from Rocq, in `{len(directories)}` "
                f"directories; the integration patches change `{len(patched)}` upstream files (OCaml sources for the most "
                f"part, with build files and files of the C library). It adds `{len(domains)}` Eva domains that are "
                "selected by name (`-eva-domains verified-*`) next to the native ones, and bundles the `fc-certc` checker "
                "([`./verified/fc_certc/`](./verified/fc_certc/fc_certc.py))."
            ),
            "",
            (
                "What the Rocq proofs state about each module, and which extracted functions Frama-C calls on live data, is "
                f"reported by the [README of that repository]({VERIFICATION_REPO}#readme) from its evidence ledger. This file "
                "restates neither. An earlier version of this file counted GitHub issues as eliminated by the fork; that "
                "count is withdrawn until the defect ledger of that repository computes it."
            ),
        ]
    )

    by_layer: dict[str, list[str]] = {}
    for core in manifest["cores"]:
        by_layer.setdefault(core["layer"], []).append(core["core"])
    for entry in modules:
        if entry["layer"] not in by_layer:
            by_layer.setdefault(entry["layer"], []).append(
                entry.get("core", Path(entry["path"]).stem)
            )
    rows = []
    for layer in sorted(
        by_layer,
        key=lambda name: list(LAYERS).index(name) if name in LAYERS else len(LAYERS),
    ):
        names = sorted(set(by_layer[layer]))
        rows.append(
            f"| {LAYERS.get(layer, f'`{layer}`')} | `{len(names)}` | {', '.join(f'`{n}`' for n in names)} |"
        )
    wired = "\n".join(
        [
            (
                "The extracted OCaml is imported read-only from Frama-C-Verification and checksummed in "
                "[`./verified/VERIFIED_MANIFEST.json`](./verified/VERIFIED_MANIFEST.json). The table lists the modules of "
                "each integration layer as the manifest records them; a module linked by two layers appears in both. It "
                "says where a module is linked, not how much of Frama-C's behaviour it decides."
            ),
            "",
            "| Layer | Modules | Cores |",
            "| :--- | ---: | :--- |",
            *rows,
        ]
    )

    differing = len(classification)
    category_text = ", ".join(
        f"`{count}` under `{name}`" for name, count in sorted(categories.items())
    )
    if any("attribution" in entry for entry in classification.values()):
        # Generated input: the entries come from the ablation records of Frama-C-Verification.
        attributed = {
            name: count for name, count in categories.items() if name != "unattributed"
        }
        attributed_text = ", ".join(
            f"`{count}` under `{name}`" for name, count in sorted(attributed.items())
        )
        assessment = (
            "- **Assessment** ([`./verified/scripts/run_fork_assessment.py`](./verified/scripts/run_fork_assessment.py)): runs "
            f"the fork's own cases and `{ptests_suites()}` upstream `ptests` suites, and fails on a result that differs "
            f"from upstream's oracle without being listed. `{differing}` results are listed in "
            "[`./verified/tests/ptests_classification.json`](./verified/tests/ptests_classification.json), copied by the sync "
            "from the classification files that Frama-C-Verification generates from its ablation records. "
            f"`{sum(attributed.values())}` have a change attributed to a layer or to an issue ({attributed_text}): "
            "`soundness_fix` holds the changes whose computed impact is `soundness`; `precision` holds every other "
            "attributed change; for most of them no impact is computed. "
            f"`{categories.get('unattributed', 0)}` are listed under `unattributed`: their result changes when a layer is "
            "applied and neither a layer nor an issue is credited with the change "
            f"([`docs/TEST_ORACLE_ATTRIBUTION.md`]({VERIFICATION_REPO}/blob/main/docs/TEST_ORACLE_ATTRIBUTION.md)); the "
            "assessment reports them and does not fail on them. No pass count is printed here because no assessment report "
            "is committed in this repository."
        )
    else:
        assessment = (
            "- **Assessment** ([`./verified/scripts/run_fork_assessment.py`](./verified/scripts/run_fork_assessment.py)): runs "
            f"the fork's own cases and `{ptests_suites()}` upstream `ptests` suites, and fails on a result that differs "
            f"from upstream's oracle without being listed. `{differing}` results are listed as differing in "
            "[`./verified/tests/ptests_classification.json`](./verified/tests/ptests_classification.json), each with a "
            f"category written by hand ({category_text}). The categories have not been checked by reverting the change "
            "they are attributed to, and no pass count is printed here because no assessment report is committed in this "
            "repository."
        )
    verification = "\n".join(
        [
            (
                "- **Manifest and hygiene audit** ([`./verified/scripts/audit_manifest.py`](./verified/scripts/audit_manifest.py)): "
                f"checks the SHA-256 of the `{len(files)}` files the manifest lists (`{kinds['extracted_core']}` extracted, "
                f"`{kinds['audited_shim']}` shims, `{kinds['adapter']}` adapters, `{kinds['fc_certc_tool']}` `fc-certc` files), "
                "scans the extracted OCaml for `Obj.magic`, `assert false`, physical equality and mutable references, and "
                f"compares each of the `{len(patched)}` patched upstream files with the upstream base commit plus its layer "
                "patches, as [`./verified/scripts/sync_from_verification.py`](./verified/scripts/sync_from_verification.py) "
                f"rebuilds it (`{len(rebuilt)}` rebuilt; `{len(not_applied)}` with a layer patch that does not apply to that "
                "base)."
            ),
            assessment,
            (
                "- **Not verified:** the patched upstream files, the adapters and shims counted above, the rest of Frama-C, and "
                "the external provers."
            ),
        ]
    )
    return {"headline": headline, "wired": wired, "verification": verification}


_BLOCK = "(<!-- BEGIN GENERATED: {id} [^\n]*-->\n)(.*?)(<!-- END GENERATED: {id} -->)"


def rendered() -> str:
    text = README.read_text(encoding="utf-8")
    for block_id, body in blocks().items():
        pattern = re.compile(_BLOCK.format(id=re.escape(block_id)), re.DOTALL)
        found = list(pattern.finditer(text))
        if len(found) != 1:
            raise SystemExit(
                f"README.md: expected exactly one generated block `{block_id}`"
            )
        match = found[0]
        text = (
            text[: match.start()]
            + match.group(1)
            + body
            + "\n"
            + match.group(3)
            + text[match.end() :]
        )
    return text


def main() -> int:
    text = rendered()
    if "--check" in sys.argv[1:]:
        if README.read_text(encoding="utf-8") != text:
            print(
                "README.md is out of date: run `python3 verified/scripts/render_readme.py`"
            )
            return 1
        print("README.md generated blocks are current")
        return 0
    README.write_text(text, encoding="utf-8", newline="\n")
    print("rendered README.md")
    return 0


if __name__ == "__main__":
    sys.exit(main())
