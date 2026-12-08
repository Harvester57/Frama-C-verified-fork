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
  4. Verifies LF line endings across all fork-added files.
"""

from __future__ import annotations

import hashlib
import json
import re
import sys
from pathlib import Path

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


def main() -> int:
    errors: list[str] = []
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

    # 3. Verify patched upstream file lists are disjoint and exist
    patched = manifest.get("patched_upstream_files", {})
    seen: dict[str, str] = {}
    for layer, plist in patched.items():
        for rel in plist:
            if not (FORK_ROOT / rel).is_file():
                errors.append(f"Patched upstream file missing ({layer}): {rel}")
            if rel in seen:
                errors.append(
                    f"Overlapping patched file across layers {seen[rel]} and {layer}: {rel}"
                )
            seen[rel] = layer

    # 4. Verify LF endings on all fork-added scripts, workflows, and dune files
    extra_dirs = [
        FORK_ROOT / "verified" / "scripts",
        FORK_ROOT / "verified" / "docker",
        FORK_ROOT / "src" / "verified_cores",
        FORK_ROOT / "src" / "verified_engine_cores",
        FORK_ROOT / "src" / "verified_non_eva_cores",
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
                errors.append(f"CRLF line endings in {f.relative_to(FORK_ROOT).as_posix()}")

    if errors:
        print(f"AUDIT FAILED ({len(errors)} error(s)):", file=sys.stderr)
        for e in errors:
            print(f"  - {e}", file=sys.stderr)
        return 1

    print(
        f"AUDIT PASSED: {manifest['core_count']} verified cores "
        f"({extracted_count} extracted OCaml files clean), "
        f"{len(files)} SHA-256 checksums verified, "
        f"{len(seen)} disjoint patched upstream files, "
        f"0 hygiene or CRLF issues."
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
