"""Offline validation, replay, ptests comparison, and report generator for
dropin-integration/eva_ext_patch/ (8 standalone verified Eva cores layered
read-only on top of Unified v5).
"""

from __future__ import annotations

import json
import pathlib
import re
import subprocess
import sys
import tarfile
import tempfile

EVA_EXT_SUBPATCHES = [
    "eva_dune",
    "builtins_init",
    "logic_eval",
    "partitioning",
    "numerors",
    "traces",
    "mthread",
]

EXTRACTED_CORES = [
    ("BuiltinsMem_core", "builtins-mem-verified/rocq/extracted/builtins_mem_core_rocq"),
    ("InitScoping_core", "init-scoping-verified/rocq/extracted/init_scoping_core_rocq"),
    ("Partitioning_core", "partitioning-verified/rocq/extracted/partitioning_core_rocq"),
    ("LogicEval_core", "logic-eval-verified/rocq/extracted/logic_eval_core_rocq"),
    ("LogicEvalExt_core", "logic-eval-ext-verified/rocq/extracted/logic_eval_ext_core_rocq"),
    ("Numerors_core", "numerors-verified/rocq/extracted/numerors_core_rocq"),
    ("Traces_core", "traces-verified/rocq/extracted/traces_core_rocq"),
    ("Mthread_core", "mthread-verified/rocq/extracted/mthread_core_rocq"),
]

# Files in engine_patch that eva_ext_patch composes on top of explicitly.
ALLOWED_ENGINE_ADDITIVE = {
    "plugins/eva/src/dune",
    "plugins/eva/src/partitioning/trace_partitioning.ml",
}


def patch_touched_files(patch_path: pathlib.Path) -> set[str]:
    files: set[str] = set()
    for line in patch_path.read_text(encoding="utf-8").splitlines():
        if line.startswith("+++ b/"):
            files.add(line[6:].strip())
    return files


def cmd_check_composition(root: pathlib.Path, out_path: pathlib.Path) -> int:
    eva_ext_dir = root / "dropin-integration" / "eva_ext_patch"
    patches_dir = eva_ext_dir / "patches"

    subpatch_files: dict[str, list[str]] = {}
    all_eva_ext: set[str] = set()
    errors: list[str] = []

    for sub in EVA_EXT_SUBPATCHES:
        p = patches_dir / f"{sub}.patch"
        if not p.exists():
            errors.append(f"missing patch: {p}")
            continue
        fs = patch_touched_files(p)
        overlap = all_eva_ext & fs
        if overlap:
            errors.append(f"overlap between eva_ext sub-patches on {sub}: {sorted(overlap)}")
        for f in sorted(fs):
            if not f.startswith("plugins/eva/src/"):
                errors.append(f"sub-patch {sub} touches file outside plugins/eva/src/: {f}")
        all_eva_ext |= fs
        subpatch_files[sub] = sorted(fs)

    # Check disjointness against kernel_patch, non_eva_patch, v4_patch, v5_patch
    other_layers: dict[str, list[pathlib.Path]] = {
        "kernel_patch": [root / "dropin-integration/kernel_patch/verified-kernel.patch"],
        "engine_patch": [root / "dropin-integration/engine_patch/verified-engine.patch"],
        "non_eva_patch": [root / "dropin-integration/non_eva_patch/verified-non-eva.patch"],
        "v4_patch": sorted((root / "dropin-integration/v4_patch/patches").glob("*.patch")),
        "v5_patch": sorted((root / "dropin-integration/v5_patch/patches").glob("*.patch")),
    }
    layer_overlaps: dict[str, list[str]] = {}
    for lname, plist in other_layers.items():
        lfs: set[str] = set()
        for p in plist:
            if p.exists():
                lfs |= patch_touched_files(p)
        ov = sorted(all_eva_ext & lfs)
        layer_overlaps[lname] = ov
        if lname == "engine_patch":
            unexpected = [x for x in ov if x not in ALLOWED_ENGINE_ADDITIVE]
            if unexpected:
                errors.append(f"unexpected overlap with engine_patch: {unexpected}")
        elif ov:
            errors.append(f"overlap with {lname}: {ov}")

    # Audit extracted OCaml hygiene for all 8 cores
    hygiene: dict[str, dict[str, int]] = {}
    for cname, stem in EXTRACTED_CORES:
        ml = root / f"{stem}.ml"
        mli = root / f"{stem}.mli"
        if not ml.exists() or not mli.exists():
            errors.append(f"missing extracted core for {cname}: {stem}")
            continue
        txt = ml.read_text(encoding="utf-8")
        counts = {
            "obj_magic": len(re.findall(r"\bObj\.magic\b", txt)),
            "assert_false": len(re.findall(r"\bassert\s+false\b", txt)),
            "phys_eq": len(re.findall(r"==", txt)),
            "mutable_ref": len(re.findall(r"\bref\b|:=", txt)),
            "ml_lines": len(txt.splitlines()),
            "mli_lines": len(mli.read_text(encoding="utf-8").splitlines()),
        }
        hygiene[cname] = counts
        for k in ("obj_magic", "assert_false", "phys_eq", "mutable_ref"):
            if counts[k] != 0:
                errors.append(f"hygiene violation in {cname}: {k}={counts[k]}")

    report = {
        "passed": len(errors) == 0,
        "errors": errors,
        "subpatch_count": len(EVA_EXT_SUBPATCHES),
        "total_touched_files": len(all_eva_ext),
        "subpatch_files": subpatch_files,
        "layer_overlaps": layer_overlaps,
        "extracted_hygiene": hygiene,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    if errors:
        for e in errors:
            print(f"[composition] ERROR: {e}", file=sys.stderr)
        return 1
    print(
        f"[composition] OK: {len(EVA_EXT_SUBPATCHES)} sub-patches, "
        f"{len(all_eva_ext)} files under plugins/eva/src/, 8/8 cores hygiene-clean"
    )
    return 0


def check_output(rc: int, out: str, spec: dict) -> tuple[bool, list[str]]:
    reasons: list[str] = []
    if "rc" in spec and rc != spec["rc"]:
        reasons.append(f"expected rc={spec['rc']}, got rc={rc}")
    if "rc_not" in spec and rc == spec["rc_not"]:
        reasons.append(f"expected rc!={spec['rc_not']}, got rc={rc}")
    for pat in spec.get("must_contain", []):
        if pat not in out:
            reasons.append(f"missing substring: {pat!r}")
    for pat in spec.get("must_not_contain", []):
        if pat in out:
            reasons.append(f"forbidden substring present: {pat!r}")
    return len(reasons) == 0, reasons


def run_framac_cli(src_file: pathlib.Path, args: list[str], timeout: int, cwd: pathlib.Path) -> tuple[int, str]:
    cmd = ["frama-c", "-no-unicode", "-eva-msg-key=progress", str(src_file), *args]
    try:
        proc = subprocess.run(
            cmd,
            cwd=cwd,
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


def compile_probe_cmxs(ml_file: pathlib.Path, work_dir: pathlib.Path, cache: dict[str, pathlib.Path]) -> pathlib.Path:
    key = str(ml_file.resolve())
    if key in cache:
        return cache[key]
    stem = ml_file.stem
    cmxs = work_dir / f"{stem}.cmxs"
    cmd = [
        "ocamlfind",
        "ocamlopt",
        "-package",
        "frama-c.kernel,frama-c-eva.core",
        "-shared",
        str(ml_file),
        "-o",
        str(cmxs),
    ]
    proc = subprocess.run(cmd, cwd=work_dir, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        raise RuntimeError(f"probe compile failed for {ml_file}:\n{proc.stdout}\n{proc.stderr}")
    cache[key] = cmxs
    return cmxs


def run_ocaml_probe(
    ml_file: pathlib.Path,
    repro_root: pathlib.Path,
    extra_args: list[str],
    timeout: int,
    work_dir: pathlib.Path,
    cache: dict[str, pathlib.Path],
) -> tuple[int, str]:
    cmxs = compile_probe_cmxs(ml_file, work_dir, cache)
    resolved_args = [str(repro_root / a) if (repro_root / a).is_file() else a for a in extra_args]
    if not resolved_args:
        dummy = work_dir / "empty_dummy.c"
        dummy.write_text("int main(void) { return 0; }\n", encoding="utf-8")
        resolved_args = [str(dummy)]
    cmd = ["frama-c", "-no-unicode", "-load-module", str(cmxs), *resolved_args]
    try:
        proc = subprocess.run(cmd, cwd=work_dir, capture_output=True, text=True, timeout=timeout, check=False)
        return proc.returncode, proc.stdout + proc.stderr
    except subprocess.TimeoutExpired:
        return 124, "[TIMEOUT]\n"


def cmd_replay(root: pathlib.Path, mode: str, out_path: pathlib.Path) -> int:
    repro_root = root / "dropin-integration" / "eva_ext_patch" / "reproducers"
    manifest = json.loads((repro_root / "cases.json").read_text(encoding="utf-8"))
    cases = manifest["cases"]

    results = []
    defect_ok = 0
    control_ok = 0
    crashes = 0
    probe_cache: dict[str, pathlib.Path] = {}

    with tempfile.TemporaryDirectory(prefix=f"eva_ext_replay_{mode}_") as td:
        work_dir = pathlib.Path(td)
        for case in cases:
            cid = case["id"]
            timeout = int(case.get("timeout", 30))
            dfile = repro_root / (
                case["patched_defect_file"]
                if mode == "patched" and case.get("patched_defect_file")
                else case["defect_file"]
            )
            cfile = repro_root / case["control_file"]

            if case.get("kind") == "ocaml_probe":
                d_rc, d_out = run_ocaml_probe(dfile, repro_root, case["defect_args"], timeout, work_dir, probe_cache)
            else:
                d_rc, d_out = run_framac_cli(dfile, case["defect_args"], timeout, work_dir)

            expect = case["native_check"] if mode == "native" else case["patched_check"]
            d_pass, d_reasons = check_output(d_rc, d_out, expect)
            if d_pass:
                defect_ok += 1
            if mode == "patched" and d_rc != 0:
                crashes += 1

            c_rc, c_out = run_framac_cli(cfile, case["control_args"], 30, work_dir)
            c_pass, c_reasons = check_output(c_rc, c_out, case["control_check"])
            if c_pass:
                control_ok += 1
            if c_rc != 0:
                crashes += 1

            status_tag = "OK" if (d_pass and c_pass) else "FAIL"
            print(
                f"[{mode}] {status_tag:4s} #{case['issue']:3d} {cid:42s} "
                f"defect=({d_pass},rc={d_rc}) ctrl=({c_pass},rc={c_rc})"
            )
            if not d_pass:
                print(f"       defect reasons: {d_reasons}")
            if not c_pass:
                print(f"       ctrl reasons:   {c_reasons}")

            results.append(
                {
                    "id": cid,
                    "issue": case["issue"],
                    "core": case["core"],
                    "defect_rc": d_rc,
                    "defect_pass": d_pass,
                    "defect_reasons": d_reasons,
                    "defect_tail": "\n".join(d_out.splitlines()[-15:]),
                    "control_rc": c_rc,
                    "control_pass": c_pass,
                    "control_reasons": c_reasons,
                    "control_tail": "\n".join(c_out.splitlines()[-10:]),
                }
            )

    summary = {
        "mode": mode,
        "total_cases": len(cases),
        "defect_pass": defect_ok,
        "control_pass": control_ok,
        "crashes": crashes,
        "all_passed": defect_ok == len(cases) and control_ok == len(cases),
        "cases": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"[{mode}] TOTAL: defects={defect_ok}/{len(cases)} controls={control_ok}/{len(cases)} crashes={crashes}")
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
) -> dict:
    nat = extract_tar_members(nat_tgz)
    pat = extract_tar_members(pat_tgz)
    sys.path.insert(0, str(cls_path.resolve().parents[1]))
    import ptests_allowlist  # the allowlist of this layer's stack, read from the generated classification files

    classifications: dict[str, dict] = dict(
        ptests_allowlist.allowlist(cls_path.parent.name, cls_path.resolve().parents[1])
    )

    # Group log files by test case key (strip _build/default/, result*, and .res/.err.log)
    def test_key(member: str) -> str:
        # e.g. _build/default/plugins/eva/tests/value/result/foo.0.res.log -> plugins/eva/tests/value/foo.0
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
        # suite is first 4 path segments e.g. plugins/eva/tests/value
        segs = k.split("/")
        suite = "/".join(segs[:4]) if len(segs) >= 4 else k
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
    nat_replay = json.loads((out_dir / "native/eva_ext_replay.json").read_text(encoding="utf-8"))
    pat_replay = json.loads((out_dir / "patched/eva_ext_replay.json").read_text(encoding="utf-8"))

    build_sec_path = out_dir / "build_seconds.txt"
    build_seconds = float(build_sec_path.read_text(encoding="utf-8").strip()) if build_sec_path.exists() else None

    cls_path = root / "dropin-integration/eva_ext_patch/ptests_classification.json"
    ptests = compare_ptests(
        out_dir / "native/native-results.tgz",
        out_dir / "patched/patched-results.tgz",
        cls_path,
    )

    eight_dom_path = out_dir / "patched/replay_unified.json"
    eight_dom = json.loads(eight_dom_path.read_text(encoding="utf-8")) if eight_dom_path.exists() else None

    # Summarize per core
    per_core: dict[str, dict[str, int]] = {}
    for c in pat_replay["cases"]:
        d = per_core.setdefault(c["core"], {"total": 0, "fixed": 0, "controls_ok": 0})
        d["total"] += 1
        if c["defect_pass"]:
            d["fixed"] += 1
        if c["control_pass"]:
            d["controls_ok"] += 1

    eight_ok = True
    eight_summary = None
    if eight_dom is not None:
        cross = eight_dom.get("cross_layer", [])
        tot_8 = len(cross)
        bad_8 = [x for x in cross if not x.get("expectations_met", False) or x.get("crash", False)]
        eight_ok = tot_8 >= 109 and len(bad_8) == 0
        eight_summary = {
            "total": tot_8,
            "sound_and_no_crash": tot_8 - len(bad_8),
            "failures": len(bad_8),
        }

    overall_passed = (
        comp["passed"]
        and nat_replay["all_passed"]
        and pat_replay["all_passed"]
        and pat_replay["crashes"] == 0
        and len(ptests["unexpected"]) == 0
        and eight_ok
    )

    report = {
        "passed": overall_passed,
        "build_seconds": build_seconds,
        "composition": comp,
        "per_core": per_core,
        "native_replay": {
            "total_cases": nat_replay["total_cases"],
            "reproduced": nat_replay["defect_pass"],
            "controls_passed": nat_replay["control_pass"],
            "all_passed": nat_replay["all_passed"],
        },
        "patched_replay": {
            "total_cases": pat_replay["total_cases"],
            "fixed": pat_replay["defect_pass"],
            "controls_passed": pat_replay["control_pass"],
            "crashes": pat_replay["crashes"],
            "all_passed": pat_replay["all_passed"],
        },
        "ptests": ptests,
        "eight_domain_simultaneous": eight_summary,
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
        f"8dom={eight_summary}"
    )
    return 0 if overall_passed else 1


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: eva_ext_report.py <check-composition|replay|report> ...", file=sys.stderr)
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
