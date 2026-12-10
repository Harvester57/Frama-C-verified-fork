#!/usr/bin/env python3
"""Update the clean `master` branch from official upstream Frama-C.

GitHub rejects CEA's 2014 301 MB historical blob in upstream git history, so
`master` in Frama-C-verified-fork maintains a clean linear series of exact
upstream tree snapshots (zero fork edits, exact upstream tree hashes).

Usage:
    python3 verified/scripts/sync_upstream_master.py [--ref master] [--push]
"""

from __future__ import annotations

import argparse
import subprocess
from pathlib import Path

FORK_ROOT = Path(__file__).resolve().parents[2]
UPSTREAM_URL = "https://git.frama-c.com/pub/frama-c.git"


def git(*args: str, check: bool = True) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", "-C", str(FORK_ROOT), *args],
        capture_output=True,
        text=True,
        check=check,
    )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--ref", default="master", help="Upstream branch, tag, or commit."
    )
    parser.add_argument(
        "--push", action="store_true", help="Push updated master to origin."
    )
    args = parser.parse_args()

    # Ensure upstream remote exists
    remotes = git("remote").stdout.splitlines()
    if "upstream" not in remotes:
        git("remote", "add", "upstream", UPSTREAM_URL)

    # Fetch shallowly to avoid pulling 2014 >100MB blobs
    git("fetch", "--depth=1", "upstream", args.ref)
    up_sha = git("rev-parse", "FETCH_HEAD").stdout.strip()
    up_tree = git("rev-parse", "FETCH_HEAD^{tree}").stdout.strip()
    up_subj = git("log", "-1", "--format=%s", "FETCH_HEAD").stdout.strip()

    cur_master = git("rev-parse", "master").stdout.strip()
    cur_tree = git("rev-parse", "master^{tree}").stdout.strip()

    if up_tree == cur_tree:
        print(
            f"[sync-master] master is already identical to upstream {args.ref} ({up_sha[:12]})."
        )
        return 0

    msg = (
        f"Sync upstream Frama-C {args.ref} @ {up_sha[:10]}\n\n"
        f"Upstream-Commit: {up_sha}\n"
        f"Upstream-Subject: {up_subj}\n"
    )
    new_commit = git("commit-tree", up_tree, "-p", cur_master, "-m", msg).stdout.strip()
    git("update-ref", "refs/heads/master", new_commit, cur_master)
    print(
        f"[sync-master] updated master -> {new_commit[:12]} (upstream {up_sha[:12]}: {up_subj})"
    )

    if args.push:
        git("push", "origin", "master")
        print("[sync-master] pushed master to origin")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
